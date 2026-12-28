use std::{collections::HashMap, fmt::Debug};

use eyre::{Result, anyhow, bail, ensure};
use fixedbitset::FixedBitSet;
use tracing::field;
use wasmparser::{FunctionBody, Operator, RelocationEntry};

use crate::{
    read::{GlobalId, InputFuncId, InputModule, MemoryId, SymbolIndex, TableId, TagId},
    reloc::{DataSymbol, RelocDetails},
    tracing_support::perf_span,
    util::{shift_range, wasm_reloc_range},
};

#[derive(Debug, PartialEq, Eq, Hash, Copy, PartialOrd, Ord, Clone)]
pub enum DepNode {
    Function(InputFuncId),
    DataSymbol(SymbolIndex),
    Global(GlobalId),
    Table(TableId),
    Tag(TagId),
    Memory(MemoryId),
}

/// The position of a [`DepNode`] among all nodes of a module, see [`NodeIds`].
pub type NodeId = u32;

/// Numbers all nodes of a module consecutively, in the order of [`DepNode`].
#[derive(Debug, Clone, Copy, Default)]
pub struct NodeIds {
    /// The first id of each kind of node, followed by the number of all nodes.
    starts: [usize; 7],
}

impl NodeIds {
    fn new(module: &InputModule) -> Result<Self> {
        let table_count = module.imported_tables_num + module.tables.len();
        ensure!(
            module.reloc_info.indirect_table < table_count,
            "Invalid table index in the symbol of the indirect function table"
        );
        Self::from_counts([
            module.imported_funcs.len() + module.defined_funcs.len(),
            module.reloc_info.symbols.len(),
            module.imported_globals_num + module.globals.len(),
            table_count,
            module.imported_tags_num + module.tags.len(),
            // The main memory is always considered used, even if the module does not have it.
            (module.imported_memories_num + module.memories.len()).max(1),
        ])
    }

    fn from_counts(counts: [usize; 6]) -> Result<Self> {
        let mut starts = [0; 7];
        for (kind, count) in counts.into_iter().enumerate() {
            starts[kind + 1] = starts[kind] + count;
        }
        ensure!(NodeId::try_from(starts[6]).is_ok(), "too many symbols");
        Ok(Self { starts })
    }

    pub fn count(&self) -> usize {
        self.starts[6]
    }

    /// The id of a node, or `None` if the module does not have it.
    pub fn get(&self, node: DepNode) -> Option<NodeId> {
        let (kind, index) = match node {
            DepNode::Function(index) => (0, index),
            DepNode::DataSymbol(index) => (1, index),
            DepNode::Global(index) => (2, index),
            DepNode::Table(index) => (3, index),
            DepNode::Tag(index) => (4, index),
            DepNode::Memory(index) => (5, index),
        };
        let id = self.starts[kind] + index;
        (id < self.starts[kind + 1]).then_some(id as NodeId)
    }

    pub fn id(&self, node: DepNode) -> NodeId {
        self.get(node)
            .unwrap_or_else(|| panic!("{node:?} is out of range"))
    }

    pub fn node(&self, id: NodeId) -> DepNode {
        let id = id as usize;
        let kind = self.starts[1..].partition_point(|&end| end <= id);
        let index = id - self.starts[kind];
        match kind {
            0 => DepNode::Function(index),
            1 => DepNode::DataSymbol(index),
            2 => DepNode::Global(index),
            3 => DepNode::Table(index),
            4 => DepNode::Tag(index),
            5 => DepNode::Memory(index),
            _ => unreachable!("node ids are only created by `Self::id`"),
        }
    }
}

/// The direct dependencies of all nodes.
///
/// There can be millions of nodes, most of them with a few dependencies. A collection per node
/// would scatter them all over the heap, so all dependencies are in one list instead.
pub struct DepGraph {
    pub ids: NodeIds,
    /// The dependencies of node `id` are at `starts[id]..starts[id + 1]` in `targets`.
    starts: Vec<usize>,
    targets: Vec<NodeId>,
}

impl DepGraph {
    fn new(ids: NodeIds, edges: Vec<(NodeId, NodeId)>) -> Self {
        // Group the edges by their origin with a counting sort.
        let mut starts = vec![0; ids.count() + 1];
        for &(from, _) in &edges {
            starts[from as usize + 1] += 1;
        }
        for id in 0..ids.count() {
            starts[id + 1] += starts[id];
        }
        // This moves each start to the end of its group, which is where the next group starts.
        let mut targets = vec![0; edges.len()];
        for (from, to) in edges {
            let slot = &mut starts[from as usize];
            targets[*slot] = to;
            *slot += 1;
        }
        // Then sort each group and move it to the front, without the duplicates.
        let mut kept = 0;
        let mut group_start = 0;
        for start in &mut starts[..ids.count()] {
            let group = group_start..*start;
            group_start = group.end;
            targets[group.clone()].sort_unstable();
            *start = kept;
            for index in group {
                let target = targets[index];
                if kept == *start || targets[kept - 1] != target {
                    targets[kept] = target;
                    kept += 1;
                }
            }
        }
        starts[ids.count()] = kept;
        targets.truncate(kept);
        Self {
            ids,
            starts,
            targets,
        }
    }

    /// The direct dependencies of a node, sorted and without duplicates.
    pub fn dependencies(&self, id: NodeId) -> &[NodeId] {
        let id = id as usize;
        &self.targets[self.starts[id]..self.starts[id + 1]]
    }

    /// A graph of functions, for testing.
    #[cfg(test)]
    pub fn of_functions(count: usize, edges: &[(NodeId, NodeId)]) -> Self {
        let ids = NodeIds::from_counts([count, 0, 0, 0, 0, 0]).unwrap();
        Self::new(ids, edges.to_vec())
    }
}

pub struct Dependencies {
    pub graph: DepGraph,
    pub stub_fns: FixedBitSet,
}

pub fn get_dependencies(module: &InputModule) -> Result<Dependencies> {
    let perf_span = perf_span!(
        "gather dependencies",
        id_count = field::Empty,
        node_count = field::Empty
    );
    let _perf_span = perf_span.enter();

    struct Builder<'a, 'm>(Vec<(NodeId, NodeId)>, &'a InputModule<'m>, NodeIds);
    impl Builder<'_, '_> {
        fn add_dep(&mut self, a: DepNode, b: DepNode) -> Result<()> {
            let (Some(from), Some(to)) = (self.2.get(a), self.2.get(b)) else {
                bail!("Invalid dependency of {a:?} on {b:?}, index out of range");
            };
            self.0.push((from, to));
            Ok(())
        }
        fn add_reloc_dep(&mut self, a: DepNode, relocation: &RelocationEntry) -> Result<()> {
            let target = match self.1.reloc_info.expand_relocation(relocation)? {
                RelocDetails::TypeIndex { .. } => None,
                RelocDetails::MemoryAddr(details) => {
                    Some(DepNode::DataSymbol(details.symbol_index))
                }
                RelocDetails::TableIndex(details) => Some(DepNode::Function(details.index)),
                RelocDetails::RelTableIndex(details) => Some(DepNode::Function(details.index)),
                RelocDetails::FunctionIndex(details) => Some(DepNode::Function(details.index)),
                RelocDetails::TableNumber(details) => Some(DepNode::Table(details.index)),
                RelocDetails::GlobalIndex(details) => Some(DepNode::Global(details.index)),
                RelocDetails::TagIndex(details) => Some(DepNode::Tag(details.index)),
                RelocDetails::FunctionOffset(details) => Some(DepNode::Function(details.index)),
                RelocDetails::SectionOffset(_) => None,
            };
            if let Some(target) = target {
                self.add_dep(a, target)?;
            };
            Ok(())
        }
    }

    let ids = NodeIds::new(module)?;
    perf_span.record("id_count", ids.count());
    // Every symbol has an id, but hardly any are nodes except the defined data symbols.
    let unused_ids = module.reloc_info.symbols.len() - module.reloc_info.data_symbols.len();
    perf_span.record("node_count", ids.count() - unused_ids);
    let mut deps = Builder(Vec::new(), module, ids);
    let mut fns_with_relocs = vec![false; module.imported_funcs.len() + module.defined_funcs.len()];

    let perf_span = perf_span!("function deps from relocs", func_count = field::Empty);
    let perf_guard = perf_span.enter();
    let mut func_count = 0usize;
    for dep_entry in iter_functions_with_relocs(module) {
        let (func_index, entry) = dep_entry?;
        if !std::mem::replace(&mut fns_with_relocs[func_index], true) {
            func_count += 1;
        }
        deps.add_reloc_dep(DepNode::Function(func_index), entry)?;
    }
    perf_span.record("func_count", func_count);
    perf_guard.exit();

    let perf_span = perf_span!("stub function check", stub_count = field::Empty);
    let perf_guard = perf_span.enter();
    // See issue #29 for why we detect stub functions that aren't covered by reloc data
    let mut stub_fns = FixedBitSet::new();
    let imported_fns_len = module.imported_funcs.len();
    let mut unexpected_ops: HashMap<String, (usize, InputFuncId)> = HashMap::new();

    for (i, defined_func) in module.defined_funcs.iter().enumerate() {
        let idx = imported_fns_len + i;
        if fns_with_relocs[idx] {
            continue;
        }

        if let Some(targets) = validate_no_reloc_stub(&defined_func.body, idx, &mut unexpected_ops)?
        {
            stub_fns.grow_and_insert(idx);
            for target in targets {
                deps.add_dep(DepNode::Function(idx), DepNode::Function(target))?;
            }
        }
    }

    if !unexpected_ops.is_empty() {
        for (op, (count, sample)) in &unexpected_ops {
            tracing::warn!(
                "skipped {count} func(s) with missing reloc info, {op} looks too complicated for a stub (e.g. func[{sample}] {:?})",
                module.names.functions.get(sample).unwrap_or(&"<anon>")
            );
        }
    }
    perf_span.record("stub_count", stub_fns.count_ones(..));
    perf_guard.exit();

    let perf_span = perf_span!("data dependencies");
    let perf_span = perf_span.enter();
    for dep_entry in iter_data_dependencies(module) {
        match dep_entry? {
            DataDependency::Reloc(data_symbol, entry) => {
                deps.add_reloc_dep(DepNode::DataSymbol(data_symbol.symbol_index), entry)?
            }
            DataDependency::Containment { container, inner } => {
                deps.add_dep(
                    DepNode::DataSymbol(container.symbol_index),
                    DepNode::DataSymbol(inner.symbol_index),
                )?;
            }
            DataDependency::DirectedOverlap {
                from,
                to,
                back_to,
                container,
            } => {
                if let Some(container) = container {
                    deps.add_dep(
                        DepNode::DataSymbol(container.symbol_index),
                        DepNode::DataSymbol(to.symbol_index),
                    )?;
                }
                deps.add_dep(
                    DepNode::DataSymbol(from.symbol_index),
                    DepNode::DataSymbol(to.symbol_index),
                )?;
                deps.add_dep(
                    DepNode::DataSymbol(to.symbol_index),
                    DepNode::DataSymbol(back_to.symbol_index),
                )?;
            }
        }
    }
    perf_span.exit();

    let perf_span = perf_span!("globals");
    let perf_span = perf_span.enter();
    for (&global_index, &symbol_index) in &module.reloc_info.symbol_as_global {
        deps.add_dep(
            DepNode::Global(global_index),
            DepNode::DataSymbol(symbol_index),
        )?;
    }
    perf_span.exit();

    // Global symbols exporting the memory address of a symbol depend on that symbols
    Ok(Dependencies {
        graph: DepGraph::new(ids, deps.0),
        stub_fns,
    })
}

fn iter_functions_with_relocs<'m>(
    module: &'m InputModule,
) -> impl Iterator<Item = Result<(InputFuncId, &'m RelocationEntry)>> {
    let code_relocs = module.reloc_info.iter_code_relocs();
    let code_section_offset = module.reloc_info.code_section_reloc_base();
    let mut function_index = 0;
    code_relocs.map(move |entry| {
        let reloc_file_range = shift_range(wasm_reloc_range(entry), code_section_offset);
        // We do an exponential search for a function that contains the relocation's target range.
        let found_index = crate::util::exponential_partition_point(
            &module.defined_funcs[function_index..],
            // We need a monotone predicate: whatever the function's body ends before the relocation range.
            // Uses the fact that `reloc_file_range` is never empty and fully contained in the funcs body.
            |func| reloc_file_range.end > func.body.range().end,
        );
        function_index += found_index;
        if function_index >= module.defined_funcs.len() {
            bail!("Invalid relocation entry {entry:?}, no function contains its relocation range");
        }
        let func_index = module.imported_funcs.len() + function_index;
        Ok((func_index, entry))
    })
}

fn validate_no_reloc_stub(
    body: &FunctionBody<'_>,
    func_id: InputFuncId,
    unexpected_ops: &mut HashMap<String, (usize, InputFuncId)>,
) -> Result<Option<Vec<InputFuncId>>> {
    // Three reasons why a function could have no relocations:
    // 1) it is a stub function which is missing them, as in #29
    // 2) it is a simple function that doesn't refer to indices that need relocating.
    // 3) it is a complex function that is missing relocation information
    // We only want to handle the first case here, and emit warning for the third case.
    // To keep noise down, we err on the side of classifying a function as 2) for op-codes that
    // we don't recognize.
    fn surely_needs_reloc_information(op: &Operator) -> bool {
        matches!(
            op, //
            | Operator::Call { .. }     // part of a normal stub, anyway
            | Operator::ReturnCall { .. }
            | Operator::CallIndirect { .. }
            | Operator::ReturnCallIndirect { .. }
            | Operator::RefFunc { .. }
            | Operator::GlobalGet { .. }
            | Operator::GlobalSet { .. }
            | Operator::TableGet { .. }
            | Operator::TableSet { .. }
            | Operator::TableSize { .. }
            | Operator::TableGrow { .. }
            | Operator::TableFill { .. }
            | Operator::TableInit { .. }
            | Operator::TableCopy { .. }
            | Operator::MemoryInit { .. }
            | Operator::DataDrop { .. }
            | Operator::ElemDrop { .. }
        )
        // There might be more operators to add in the future. At the moment, we miss
        // out on a warning on even more complicated functions that do for some reason
        // not use one of the operators above.
    }
    let mut targets = vec![];
    let mut ops = body.get_operators_reader()?;
    let mut needs_reloc_info = false;
    let mut is_simple_stub = true;
    while !ops.eof() {
        let op = ops.read()?;
        needs_reloc_info |= surely_needs_reloc_information(&op);
        match op {
            // We expect the following operators in a simple stub:
            Operator::Call { function_index } => targets.push(function_index as usize),
            Operator::LocalGet { .. } | Operator::Return | Operator::End => {}
            // Any other operator signals a more complicated stub and will get warned on.
            op if needs_reloc_info => {
                let name = op_short_name(&op);
                let entry = unexpected_ops.entry(name).or_insert((0, func_id));
                entry.0 += 1;
                return Ok(None);
            }
            _ => is_simple_stub = false,
        }
    }

    let any_targets = !targets.is_empty();
    Ok((is_simple_stub && any_targets).then_some(targets))
}

fn op_short_name(op: &Operator) -> String {
    let dbg = format!("{op:?}");
    dbg.split(|c: char| !c.is_alphanumeric() && c != '_')
        .next()
        .unwrap_or("<unknown>")
        .to_owned()
}

enum DataDependency<'a> {
    // Relocation entry targets a data symbol
    Reloc(&'a DataSymbol, &'a RelocationEntry),
    // A datasymbol contains another data symbol.
    // We insert a dependency from the larger symbol on the contained symbol, because it is "free".
    // Any split requiring the larger symbol can also require the smaller one without any size increase.
    // It is also required, because `Self::Reloc` reports only the smallest datasymbol the relocation
    // is targeting as the dependent.
    Containment {
        container: &'a DataSymbol,
        inner: &'a DataSymbol,
    },
    // Two (or more) datasymbols are overlapping.
    // I'm not super sure this case is very common or even exists. It is the most complicated to handle.
    // We report up to four symbols. 'to' overlaps both 'from' and 'back_to'. 'back_to' also implies a dependency
    // on 'from' through containment or overlap. Finally 'container', if any, contains 'to'.
    // All overlapping items will imply dependencies among themselves. This is important, as otherwise
    // memory might get initialized more than once.
    DirectedOverlap {
        from: &'a DataSymbol,
        to: &'a DataSymbol,
        back_to: &'a DataSymbol,
        container: Option<&'a DataSymbol>,
    },
}

macro_rules! emit_iter_err {
    ($a:expr) => {
        match $a {
            Err(e) => return Some(Err(e.into())),
            Ok(o) => o,
        }
    };
}

#[rustfmt::skip] // I disagree with having extra indentation for the loop on its own line
fn iter_data_dependencies<'m>(
    module: &'m InputModule,
) -> impl Iterator<Item = Result<DataDependency<'m>>> {
    let data_section_offset = module.reloc_info.data_section_reloc_base();
    let mut data_relocs = module.reloc_info.iter_data_relocs().peekable();
    let mut data_symbols = module.reloc_info.data_symbols.iter().peekable();

    // You should read the following as a generator, that yields dependencies one-by-one. "Real" generators
    // are still unstable though.

    // We go through both data relocs and symbols in one pass, picking up dependencies as we go.
    // Keep in mind that `data_symbols` and `data_relocs` are both sorted by start offset.
    // Keep a stack of datasymbols, reverse sorted by end, of symbols that might still overlap.
    let mut overlap_candidates: Vec<&DataSymbol> = vec![];
    std::iter::from_fn(move || loop {
        if let Some(&entry) = data_relocs.peek() {
            let reloc_file_range = shift_range(wasm_reloc_range(entry), data_section_offset);
            let should_handle_reloc = match data_symbols.peek() {
                None => true,
                Some(next_symbol) => next_symbol.range.start >= reloc_file_range.end,
            };
            if should_handle_reloc {
                let entry = data_relocs.next().unwrap();
                // pop until we overlap
                while overlap_candidates.last().is_some_and(|&back| {
                    // !reloc_file_range.is_overlapping(back.range)
                    !((reloc_file_range.start < back.range.end)
                        & (back.range.start < reloc_file_range.end))
                }) {
                    let _ = overlap_candidates.pop();
                }
                // The relocation belongs to the innermost symbol containing its start,
                // and must lie fully inside it.
                let &target = emit_iter_err!(overlap_candidates.last().ok_or_else(|| anyhow!(
                    "Invalid relocation entry {entry:?} not overlapping any data symbols"
                )));
                if !(target.range.start <= reloc_file_range.start
                    && reloc_file_range.end <= target.range.end)
                {
                    emit_iter_err!(Err(anyhow!(
                        "Invalid relocation entry {entry:?} not fully contained inside its data symbol"
                    )))
                }
                return Some(Ok(DataDependency::Reloc(target, entry)));
            }
        }

        let next_symbol = data_symbols.next()?;
        // First pop off all symbols that come before the next one (no overlaps)
        while overlap_candidates
            .last()
            .is_some_and(|&candidate| candidate.range.end <= next_symbol.range.start)
        {
            overlap_candidates.pop();
        }

        // next_symbol now overlaps or is contained in all items on the stack
        let mut container = None;
        let last = overlap_candidates.last().cloned(); // saved from mutability below
        'candidate_loop: for candidate in &mut overlap_candidates {
            let is_contained = next_symbol.range.end <= candidate.range.end;
            debug_assert!(
                !is_contained || candidate.range.start <= next_symbol.range.start,
                "input not sorted"
            );
            if is_contained {
                container = Some(*candidate);
                continue 'candidate_loop;
            }
            // we found an overlap! Replace this candidate with next_symbol, then
            let back_to = std::mem::replace(candidate, next_symbol);
            return Some(Ok(DataDependency::DirectedOverlap {
                from: last.unwrap(),
                to: next_symbol,
                back_to,
                container,
            }));
        }

        // if we reach here, then the next symbol is contained in all items on the stack
        if let Some(container) = container {
            // Keep the inner symbol as a candidate: relocations inside it must be attributed to
            // it, the smallest symbol containing them, and not to its container. Otherwise a
            // module that only needs the inner symbol would miss the relocation's target.
            overlap_candidates.push(next_symbol);
            return Some(Ok(DataDependency::Containment {
                container,
                inner: next_symbol,
            }));
        };

        // No item on the stack, make this the only one and check the next one
        overlap_candidates.push(next_symbol);
    })
}

#[cfg(test)]
mod tests {
    use wasmparser::{BinaryReader, RelocationType, SymbolFlags, SymbolInfo, Table};

    use super::*;
    use crate::read::DefinedFunc;

    /// A module with one table and one function, whose body is `call 7`.
    fn module_with_invalid_call() -> InputModule<'static> {
        let table = BinaryReader::new(&[0x70, 0x00, 0x01], 0).read::<Table>();
        let body = BinaryReader::new(&[0x00, 0x10, 0x87, 0x80, 0x80, 0x80, 0x00, 0x0b], 0);
        let mut module = InputModule {
            tables: vec![table.unwrap()],
            defined_funcs: vec![DefinedFunc {
                type_id: 0,
                body: FunctionBody::new(body),
            }],
            ..Default::default()
        };
        // The code section and an empty data section.
        module.reloc_info.relocatable_ranges = vec![0..8, 8..8];
        module.reloc_info.data_section_index = 1;
        module
    }

    #[test]
    fn stub_calling_a_missing_function_is_an_error() {
        assert!(get_dependencies(&module_with_invalid_call()).is_err());
    }

    #[test]
    fn relocation_to_a_missing_function_or_symbol_is_an_error() {
        let dependencies_with_relocation = |function_index, symbol_index| {
            let mut module = module_with_invalid_call();
            module.reloc_info.symbols = vec![SymbolInfo::Func {
                flags: SymbolFlags::BINDING_LOCAL,
                index: function_index,
                name: None,
            }];
            let relocation = RelocationEntry {
                ty: RelocationType::FunctionIndexLeb,
                offset: 2,
                index: symbol_index,
                addend: 0,
            };
            module.reloc_info.relocs = HashMap::from([(0, vec![relocation])]);
            get_dependencies(&module)
        };
        assert!(dependencies_with_relocation(0, 0).is_ok());
        assert!(dependencies_with_relocation(1, 0).is_err());
        assert!(dependencies_with_relocation(0, 1).is_err());
    }

    #[test]
    fn missing_indirect_function_table_is_an_error() {
        let mut module = module_with_invalid_call();
        assert!(NodeIds::new(&module).is_ok());
        module.reloc_info.indirect_table = 1;
        assert!(NodeIds::new(&module).is_err());
    }

    #[test]
    fn too_many_nodes_are_an_error() {
        let limit = NodeId::MAX as usize;
        assert!(NodeIds::from_counts([limit, 0, 0, 0, 0, 0]).is_ok());
        assert!(NodeIds::from_counts([limit, 1, 0, 0, 0, 0]).is_err());
    }
}
