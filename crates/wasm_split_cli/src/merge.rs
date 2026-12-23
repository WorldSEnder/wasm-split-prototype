//! Merge shared chunks (`Options::cost_model`).
//!
//! The painter gives every distinct set of split modules that share code its own
//! chunk. With ~130 split points that can be thousands of chunks, most of them a
//! few hundred bytes, and loading one split module fetches and instantiates
//! hundreds of them.
//!
//! Merging chunk `A` (needed by splits `S_A`) with chunk `B` gives one chunk
//! needed by `S_A ∪ S_B`. That stays correct: every split that needed either
//! still loads the merged chunk before it runs. Whether it pays off depends on
//! how likely each chunk is to be loaded at all. A chunk needed by `n` splits is
//! loaded with probability `P(n) = 1 - (1 - p)^n` if each split loads independently
//! with probability `p`, and then costs `t + size`, `t` being the cost of one more
//! request in bytes. Merging saves
//! `P(|S_A|) (t + a) + P(|S_B|) (t + b) - P(|S_A ∪ S_B|) (t + a + b)`.
//! The main module is always loaded and needs no request of its own, so merging
//! `A` into it saves `P(|S_A|) (t + a) - a`.
//!
//! Greedy: take the smallest chunk, merge it where that saves the most, leave it
//! alone if nothing saves anything, repeat until a whole pass merges nothing.

use std::collections::{BTreeSet, HashMap};

use fixedbitset::FixedBitSet;
use rayon::iter::{IntoParallelRefIterator, ParallelIterator};
use wasmparser::SymbolInfo;

use crate::BernoulliCost;
use crate::dep_graph::DepNode;
use crate::options::CostModel;
use crate::read::InputModule;
use crate::split_point::{OutputModuleInfo, SplitModuleIdentifier};
use crate::tracing_support::perf_span;

/// Emitted bytes do not track input bytes exactly, but code and data dominate both.
/// Data symbols can overlap (string tail merging), so this may count some bytes twice.
fn estimated_size(module: &InputModule, info: &OutputModuleInfo) -> usize {
    let imported = module.imported_funcs.len();
    info.included_symbols
        .iter()
        .map(|node| match *node {
            DepNode::Function(func) if func >= imported => {
                let range = module.defined_funcs[func - imported].body.range();
                (range.end - range.start) as usize
            }
            DepNode::DataSymbol(symbol) => {
                let SymbolInfo::Data {
                    symbol: Some(defined_symbol),
                    ..
                } = module.reloc_info.symbols[symbol]
                else {
                    return 0;
                };
                defined_symbol.size as usize
            }
            _ => 0,
        })
        .sum()
}

struct Group {
    splits: FixedBitSet,
    /// `splits.count_ones(..)`, kept because every comparison needs it.
    split_count: usize,
    size: usize,
    is_main: bool,
    members: Vec<SplitModuleIdentifier>,
}

/// [`CostModel::Binary`] with both parameters as `f64`.
struct ExpectedCost {
    request_cost: f64,
    load_probability: f64,
}

impl ExpectedCost {
    fn load_chance(&self, splits: usize) -> f64 {
        // cap out at splits == i32::MAX, which most likely corresponds to probability 0. or 1. up to floating precision
        1.0 - (1.0 - self.load_probability).powi(splits.min(i32::MAX as usize) as i32)
    }
}

/// An [`ExpectedCost`] with the load chances for up to a number of splits precomputed.
struct CostTable {
    request_cost: f64,
    load_chances: Vec<f64>,
}

impl CostTable {
    fn new(cost: &ExpectedCost, max_splits: usize) -> Self {
        Self {
            request_cost: cost.request_cost,
            load_chances: (0..=max_splits).map(|n| cost.load_chance(n)).collect(),
        }
    }

    fn cost(&self, splits: usize, size: usize) -> f64 {
        self.load_chances[splits] * (self.request_cost + size as f64)
    }

    /// Expected bytes saved by merging `a` into `b`; negative if that costs more.
    fn saving(&self, a: &Group, b: &Group) -> f64 {
        let cost_a = self.cost(a.split_count, a.size);
        if b.is_main {
            return cost_a - a.size as f64;
        }
        let union = a.splits.union_count(&b.splits);
        cost_a + self.cost(b.split_count, b.size) - self.cost(union, a.size + b.size)
    }

    fn summary(&self, index: usize, group: &Group) -> Summary {
        Summary {
            index,
            split_count: group.split_count,
            size: group.size,
            cost: self.cost(group.split_count, group.size),
        }
    }

    /// An upper bound for [`Self::saving`] if `b` is not the main module, without looking
    /// at the split sets: their union has at least as many splits as the larger one.
    fn max_saving(&self, a: &Summary, b: &Summary) -> f64 {
        let min_union = a.split_count.max(b.split_count);
        let size = a.size + b.size;
        // Far larger than the rounding errors in `saving`, whatever the load chances are.
        let margin = 1e-9 * (self.request_cost + size as f64);
        a.cost + b.cost - self.cost(min_union, size) + margin
    }
}

/// What [`CostTable::max_saving`] needs to know about a group. Merging compares every small
/// chunk with all others, which is much faster if these numbers are next to each other.
struct Summary {
    index: usize,
    split_count: usize,
    size: usize,
    cost: f64,
}

/// Greedily merges groups for as long as that lowers the expected cost.
/// `groups[0]` must be the main module. Returns which groups survive; merged
/// groups are left empty.
fn merge_groups(groups: &mut [Group], cost: &ExpectedCost) -> Vec<bool> {
    let mut alive: Vec<bool> = vec![true; groups.len()];
    let max_splits = groups.iter().map(|g| g.splits.len()).max().unwrap_or(0);
    let cost = CostTable::new(cost, max_splits);
    // The remaining chunks, in ascending order of their index.
    let mut chunks: Vec<Summary> = (1..groups.len())
        .map(|g| cost.summary(g, &groups[g]))
        .collect();
    loop {
        // The chunks that this pass has not looked at yet, smallest first.
        let mut queue: BTreeSet<(usize, usize)> = chunks
            .iter()
            .map(|chunk| (chunk.size, chunk.index))
            .collect();
        let mut merged_any = false;
        while let Some((_, small)) = queue.pop_first() {
            let summary = cost.summary(small, &groups[small]);
            // The main module is always a target.
            let (mut saving, mut target) = (cost.saving(&groups[small], &groups[0]), 0);
            for chunk in chunks.iter().filter(|chunk| chunk.index != small) {
                // Counting the union in `saving` is slow, and most groups can't win.
                if cost.max_saving(&summary, chunk) < saving {
                    continue;
                }
                let candidate = cost.saving(&groups[small], &groups[chunk.index]);
                // The lowest index wins a tie, so the output is reproducible.
                if candidate > saving {
                    (saving, target) = (candidate, chunk.index);
                }
            }
            if saving <= 0.0 {
                continue;
            }
            let taken = std::mem::replace(
                &mut groups[small],
                Group {
                    splits: FixedBitSet::new(),
                    split_count: 0,
                    size: 0,
                    is_main: false,
                    members: vec![],
                },
            );
            alive[small] = false;
            merged_any = true;
            let into = &mut groups[target];
            let was_queued = queue.remove(&(into.size, target));
            into.splits.union_with(&taken.splits);
            into.split_count = into.splits.count_ones(..);
            into.size += taken.size;
            into.members.extend(taken.members);
            if was_queued {
                queue.insert((into.size, target));
            }
            chunks.retain(|chunk| chunk.index != small);
            if let Some(chunk) = chunks.iter_mut().find(|chunk| chunk.index == target) {
                *chunk = cost.summary(target, into);
            }
        }
        if !merged_any {
            return alive;
        }
    }
}

pub fn merge_chunks(
    module: &InputModule,
    contents: &mut HashMap<SplitModuleIdentifier, OutputModuleInfo>,
    cost_model: &CostModel,
) {
    let BernoulliCost {
        request_cost,
        load_probability,
    } = match cost_model {
        CostModel::DisableMerging => return,
        CostModel::Binary(bernoulli_cost) => *bernoulli_cost,
    };
    let perf_span = perf_span!("merge chunks");
    let _perf_span = perf_span.enter();
    let cost = ExpectedCost {
        request_cost: request_cost as f64,
        load_probability,
    };
    let mut all: FixedBitSet = FixedBitSet::new();
    for id in contents.keys() {
        match id {
            &SplitModuleIdentifier::Split { index } => all.grow_and_insert(index),
            SplitModuleIdentifier::Chunk { needed_by } => all.union_with(needed_by),
            _ => {}
        }
    }
    let capacity = all.len();

    let mut groups = vec![Group {
        split_count: all.count_ones(..),
        splits: all,
        size: 0,
        is_main: true,
        members: vec![SplitModuleIdentifier::Main],
    }];
    // Sorted, so ties break the same way on every run and the output is reproducible.
    let mut chunk_ids: Vec<&SplitModuleIdentifier> = contents
        .keys()
        .filter(|id| matches!(id, SplitModuleIdentifier::Chunk { .. }))
        .collect();
    chunk_ids.sort();
    let sizes: Vec<usize> = chunk_ids
        .par_iter()
        .map(|id| estimated_size(module, &contents[*id]))
        .collect();
    for (id, size) in chunk_ids.into_iter().zip(sizes) {
        let SplitModuleIdentifier::Chunk { needed_by: set } = id else {
            unreachable!()
        };
        let mut splits = FixedBitSet::with_capacity(capacity);
        splits.union_with(set);
        groups.push(Group {
            split_count: splits.count_ones(..),
            splits,
            size,
            is_main: false,
            members: vec![id.clone()],
        });
    }
    let chunks_before = groups.len() - 1;
    let alive = merge_groups(&mut groups, &cost);

    // Rebuild the module map: each surviving group becomes one chunk keyed by
    // its split set, or the main module.
    let mut merged = HashMap::new();
    for (g, group) in groups.into_iter().enumerate() {
        if !alive[g] {
            continue;
        }
        let id = if group.is_main {
            SplitModuleIdentifier::Main
        } else {
            let needed_by = group.splits;
            // Every chunk is shared by at least two splits, so every union is too.
            debug_assert!(needed_by.len() > 1);
            SplitModuleIdentifier::Chunk { needed_by }
        };
        // Two groups can end with the same split set; they share one module.
        let info: &mut OutputModuleInfo = merged.entry(id).or_default();
        for member in group.members {
            if let Some(part) = contents.remove(&member) {
                info.included_symbols.extend(part.included_symbols);
            }
        }
        info.included_symbols.sort_unstable();
    }
    let chunks_after = merged
        .keys()
        .filter(|id| matches!(id, SplitModuleIdentifier::Chunk { .. }))
        .count();
    // Splits were never merged; carry them over unchanged.
    merged.extend(contents.drain());
    *contents = merged;
    tracing::info!("merged chunks: {chunks_before} -> {chunks_after}");
}

#[cfg(test)]
mod tests {
    use super::*;

    const COST: ExpectedCost = ExpectedCost {
        request_cost: 100.0,
        load_probability: 0.05,
    };

    fn group(splits: &[usize], size: usize) -> Group {
        let mut bits = FixedBitSet::with_capacity(4);
        splits.iter().for_each(|&i| bits.insert(i));
        Group {
            split_count: bits.count_ones(..),
            splits: bits,
            size,
            is_main: false,
            members: vec![],
        }
    }

    fn main_group() -> Group {
        Group {
            is_main: true,
            ..group(&[0, 1, 2, 3], 0)
        }
    }

    #[test]
    fn keeps_chunks_when_merging_would_cost_more() {
        let mut groups = vec![main_group(), group(&[0, 1], 10000), group(&[2, 3], 10000)];
        assert_eq!(merge_groups(&mut groups, &COST), vec![true, true, true]);
    }

    #[test]
    fn merges_into_chunk_that_saves_the_most() {
        // {0,1} is a subset of {0,1,2}: loading the small chunk there adds one split
        // and removes a whole request, which beats main and the unrelated {2,3}.
        let mut groups = vec![
            main_group(),
            group(&[0, 1], 10),
            group(&[0, 1, 2], 1000),
            group(&[2, 3], 1000),
        ];
        assert_eq!(
            merge_groups(&mut groups, &COST),
            vec![true, false, true, true]
        );
        assert_eq!(groups[2].size, 1010);
        assert_eq!(groups[2].splits, group(&[0, 1, 2], 0).splits);
    }

    #[test]
    fn falls_back_to_main_module() {
        // Merging into {2,3} would load its 1000 bytes in splits 0 and 1; main only
        // loads this chunk's 10 bytes everywhere.
        let mut groups = vec![main_group(), group(&[0, 1], 10), group(&[2, 3], 1000)];
        assert_eq!(merge_groups(&mut groups, &COST), vec![true, false, true]);
        assert_eq!(groups[0].size, 10);
    }

    #[test]
    fn merges_repeatedly() {
        let cost = ExpectedCost {
            request_cost: 1000.0,
            load_probability: 0.05,
        };
        let mut groups = vec![main_group(), group(&[0, 1], 40), group(&[0, 1, 2], 40)];
        let alive = merge_groups(&mut groups, &cost);
        // The two chunks merge, then the 80 B result goes into main.
        assert_eq!(alive, vec![true, false, false]);
        assert_eq!(groups[0].size, 80);
    }

    #[test]
    fn max_saving_is_an_upper_bound() {
        const SPLITS: usize = 12;
        // A small linear congruential generator, to get the same groups on every run.
        let mut state = 1u32;
        let mut random = |below: usize| {
            state = state.wrapping_mul(1664525).wrapping_add(1013904223);
            (state >> 8) as usize % below
        };
        let groups: Vec<Group> = (0..200)
            .map(|_| {
                let splits: Vec<usize> = (0..SPLITS).filter(|_| random(3) == 0).collect();
                let mut bits = FixedBitSet::with_capacity(SPLITS);
                splits.iter().for_each(|&i| bits.insert(i));
                Group {
                    split_count: bits.count_ones(..),
                    splits: bits,
                    size: random(20_000),
                    is_main: false,
                    members: vec![],
                }
            })
            .collect();
        for load_probability in [0.0, 1e-14, 0.05, 0.5, 1.0] {
            let cost = ExpectedCost {
                request_cost: 16384.0,
                load_probability,
            };
            let cost = CostTable::new(&cost, SPLITS);
            for a in &groups {
                for b in &groups {
                    let max_saving = cost.max_saving(&cost.summary(0, a), &cost.summary(0, b));
                    assert!(cost.saving(a, b) <= max_saving);
                }
            }
        }
    }
}
