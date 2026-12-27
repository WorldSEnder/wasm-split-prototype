use std::collections::{HashMap, HashSet};
use std::hash::{DefaultHasher, Hasher};

use crate::dep_graph::{DepGraph, DepNode, NodeId, NodeIds};
use crate::graph_utils::tarjan_scc::{SccId, SccSearch};
use crate::options::CostModel;
use crate::read::{ExportId, ImportId, InputFuncId, InputModule};
use crate::tracing_support::perf_span;
use crate::util::exponential_partition_point;
use eyre::{Result, anyhow, bail};
use fixedbitset::FixedBitSet;
use lazy_static::lazy_static;
use rayon::iter::{IndexedParallelIterator, IntoParallelRefMutIterator, ParallelIterator};
use regex::Regex;
use tracing::{field, trace, warn};
use wasmparser::TypeRef;

pub(crate) mod data;

pub(crate) const MAIN_MODULE: usize = 0;

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct SplitPoint {
    pub module_name: String,
    pub import: ImportId,
    pub import_func: InputFuncId,
    pub export: ExportId,
    pub export_func: InputFuncId,
}

pub fn get_split_points(module: &InputModule) -> Result<Vec<SplitPoint>> {
    let perf_span = perf_span!("discover split points", split_point_count = field::Empty);
    let _perf_span = perf_span.enter();

    macro_rules! process_imports_or_exports {
        ($pattern:expr, $map:ident, $member:ident, $id_ty:ty) => {
            let mut $map = HashMap::<(String, String), $id_ty>::new();
            {
                lazy_static! {
                    static ref PATTERN: Regex = Regex::new($pattern).unwrap();
                }

                for (id, item) in module.$member.iter().enumerate() {
                    let Some(captures) = PATTERN.captures(&item.name) else {
                        continue;
                    };
                    let (_, [module_name, unique_id]) = captures.extract();
                    $map.insert((module_name.into(), unique_id.into()), id);
                }
            }
        };
    }

    process_imports_or_exports!(
        "__wasm_split_00(.*)00_import_([0-9a-f]{32})",
        import_map,
        imports,
        ImportId
    );
    process_imports_or_exports!(
        "__wasm_split_00(.*)00_export_([0-9a-f]{32})",
        export_map,
        exports,
        ExportId
    );

    let split_points = import_map
        .drain()
        .map(|(key, import_id)| -> Result<SplitPoint> {
            let export_id = export_map
                .remove(&key)
                .ok_or_else(|| anyhow!("No corresponding export for split import {key:?}"))?;
            let export = module.exports[export_id];
            let wasmparser::Export {
                kind: wasmparser::ExternalKind::Func,
                index,
                ..
            } = export
            else {
                bail!("Expected exported function but received: {export:?}");
            };
            let &import_func = module.imported_func_map.get(&import_id).ok_or_else(|| {
                anyhow!(
                    "Expected imported function but received: {:?}",
                    &module.imports[import_id]
                )
            })?;
            Ok(SplitPoint {
                module_name: key.0,
                import: import_id,
                import_func,
                export: export_id,
                export_func: index as InputFuncId,
            })
        })
        .collect::<Result<Vec<SplitPoint>>>()?;

    if !export_map.is_empty() {
        warn!(
            "No corresponding imports for split export(s) {:?}",
            export_map.keys().collect::<Vec<_>>()
        );
    }

    // This sort here should not influence downstream results,
    // but we do it anyway for good measure since its cheap
    let mut split_points = split_points;
    split_points.sort_unstable_by_key(|split| split.export);
    perf_span.record("split_point_count", split_points.len());
    Ok(split_points)
}

#[derive(Debug, Default)]
pub struct OutputModuleInfo {
    /// Sorted, see [`Self::includes`].
    pub included_symbols: Vec<DepNode>,
    /// Sorted, see [`Self::uses_shared`].
    pub used_shared_deps: Vec<DepNode>,
    pub is_empty: bool,
    // a map segment_index -> fragments in this module, filled in by DataEmitInfo
    pub data_fragments: HashMap<usize, Vec<data::Fragment>>,
}

impl OutputModuleInfo {
    pub fn includes(&self, symbol: &DepNode) -> bool {
        self.included_symbols.binary_search(symbol).is_ok()
    }

    pub fn uses_shared(&self, symbol: &DepNode) -> bool {
        self.used_shared_deps.binary_search(symbol).is_ok()
    }

    pub fn print(&self, module_name: &str, module: &InputModule) {
        print_deps(module_name, module, &self.included_symbols);
    }
}

pub fn trace_enabled(verbose: bool) -> bool {
    verbose && tracing::event_enabled!(tracing::Level::TRACE)
}

fn print_deps(module_name: &str, module: &InputModule, reachable: &[DepNode]) {
    let format_dep = |dep: &DepNode| match dep {
        DepNode::Function(index) => {
            let name = module.names.functions.get(index);
            format!("func[{index}] <{name:?}>")
        }
        DepNode::DataSymbol(index) => {
            let symbol = module.reloc_info.symbols[*index];
            format!("{symbol:?}")
        }
        DepNode::Global(index) => {
            format!("global[{index}]")
        }
        DepNode::Table(index) => {
            format!("table[{index}]")
        }
        DepNode::Tag(index) => {
            format!("tag[{index}]")
        }
        DepNode::Memory(index) => {
            format!("memory[{index}]")
        }
    };

    trace!("SPLIT: ============== {module_name}");
    let mut total_size: u64 = 0;
    for dep in reachable.iter() {
        if let DepNode::Function(index) = dep {
            let size = index
                .checked_sub(module.imported_funcs.len())
                .map(|defined_index| {
                    let body_range = module.defined_funcs[defined_index].body.range();
                    body_range.end - body_range.start
                })
                .unwrap_or_default();
            total_size += size;
            trace!("   {} size={size:?}", format_dep(dep));
        } else {
            trace!("   {}", format_dep(dep));
        }
    }
    trace!("SPLIT: ============== {module_name}  : total size: {total_size}");
}

fn get_main_module_roots(module: &InputModule, split_points: &[SplitPoint]) -> HashSet<DepNode> {
    let mut roots: HashSet<DepNode> = HashSet::new();
    if let Some(id) = module.start {
        roots.insert(DepNode::Function(id));
    }

    // We root all imports and exports in the main module
    for func_id in 0..module.imported_funcs.len() {
        roots.insert(DepNode::Function(func_id));
    }
    for global_id in 0..module.imported_globals_num {
        roots.insert(DepNode::Global(global_id));
    }
    for table_id in 0..module.imported_tables_num {
        roots.insert(DepNode::Table(table_id));
    }
    for tag_id in 0..module.imported_tags_num {
        roots.insert(DepNode::Tag(tag_id));
    }
    for tag_id in 0..module.imported_memories_num {
        roots.insert(DepNode::Memory(tag_id));
    }
    roots.insert(module.main_memory());
    for wasmparser::Export { index, kind, .. } in module.exports.iter() {
        roots.insert(match kind {
            wasmparser::ExternalKind::Func | wasmparser::ExternalKind::FuncExact => {
                DepNode::Function(*index as usize)
            }
            wasmparser::ExternalKind::Table => DepNode::Table(*index as usize),
            wasmparser::ExternalKind::Global
                if module
                    .reloc_info
                    .split_marker_globals
                    .contains(&(*index as usize)) =>
            {
                continue;
            }
            wasmparser::ExternalKind::Global => DepNode::Global(*index as usize),
            wasmparser::ExternalKind::Tag => DepNode::Tag(*index as usize),
            wasmparser::ExternalKind::Memory => DepNode::Memory(*index as usize),
        });
    }

    // We root every unused indirect at the root
    for func_id in module.reloc_info.visible_indirects.ones() {
        roots.insert(DepNode::Function(func_id));
    }

    // finally, remove all splits points they belong in their own module
    for split_point in split_points.iter() {
        roots.remove(&DepNode::Function(split_point.export_func));
        roots.remove(&DepNode::Function(split_point.import_func));
    }
    roots
}

fn wbg_rooting_funs(_dep_graph: &DepGraph, module: &InputModule) -> HashSet<DepNode> {
    // [wasm-bindgen hack]
    // wasm_bindgen specific hack: we root all functions calling `__wbindgen_describe_cast`.
    // this is explained best with reference to the implementation in
    // https://github.com/wasm-bindgen/wasm-bindgen/blob/8ea6a42f2491ecb53ca08c44399df6ad59caf871/src/rt/mod.rs#L30
    // a non-inline function describes the incoming and outgoing types.
    // since it is generic (to allow later monomorphization), this function can not be exported.
    // calls to this function are then later rewritten by wasm-bindgen to the inserted import.
    let mut users_must_be_in_main = HashSet::new();
    let mut _wbg_describe_cast;
    let mut _wbg_describe_generic;
    for (import_id, import) in module.imports.iter().enumerate() {
        if import.module != "__wbindgen_placeholder__" || !matches!(import.ty, TypeRef::Func(_)) {
            continue;
        }
        if import.name == "__wbindgen_describe_cast" {
            let func_id = module.imported_func_map.get(&import_id).cloned().unwrap();
            _wbg_describe_cast = Some(func_id);
            users_must_be_in_main.insert(DepNode::Function(func_id));
        }
        // Since wasm-bindgen 0.128 casts are instead "generic" to avoid overhead
        // from monomorphization. Hence, they are described differently
        if import.name == "__wbindgen_describe_generic_import" {
            let func_id = module.imported_func_map.get(&import_id).cloned().unwrap();
            _wbg_describe_generic = Some(func_id);
            users_must_be_in_main.insert(DepNode::Function(func_id));
        }
    }

    // Second part of the hack is left out, which would be needed for externref: we root all functions calling wasm_bindgen imports.
    // these are all in danger of getting rewritten during the "externref" pass.
    // wasm-bindgen currently replaces instructions, converting i32 to externref when calling an "adapter"
    // these must end up in the main module.

    // Note: callers to `__wbindgen_describe_cast` will also get replaced with imports and are then
    // subject to further processing via the described externref pass.

    // TODO: iterating the whole dep graph seems excessive
    // Unfortunately, due to inlining in release mode, this means that large functions end up
    // being forced into main.
    // if let Some(wbg_describe_cast) = wbg_describe_cast {
    //     for (dep, children) in dep_graph {
    //         if children.contains(&DepNode::Function(wbg_describe_cast)) {
    //             //users_must_be_in_main.insert(*dep);
    //         }
    //     }
    // }
    users_must_be_in_main
}

fn get_split_roots(splits_in_module: &[&SplitPoint]) -> HashSet<DepNode> {
    let mut roots = HashSet::<DepNode>::new();
    for entry_point in splits_in_module {
        roots.insert(DepNode::Function(entry_point.export_func));
    }
    // TODO: handle memories by rooting memory 0 since there are no relocations to help
    //  do this during dependency analysis.
    roots
}

pub fn get_split_points_by_module(
    split_points: &[SplitPoint],
) -> HashMap<String, Vec<&SplitPoint>> {
    split_points
        .iter()
        .fold(HashMap::new(), |mut map, split_point| {
            map.entry(split_point.module_name.clone())
                .or_default()
                .push(split_point);
            map
        })
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Clone)]
pub enum SplitModuleIdentifier {
    Main,
    Split { index: usize },
    Chunk { needed_by: FixedBitSet },
}

impl SplitModuleIdentifier {
    /// Make this identifier also cover everything that requires `other`: the modules that
    /// require the result are a superset of those requiring either input.
    pub(crate) fn also_in(&mut self, other: &SplitModuleIdentifier) {
        match (&mut *self, other) {
            (SplitModuleIdentifier::Main, _) => {}
            (_, SplitModuleIdentifier::Main) => {
                *self = SplitModuleIdentifier::Main;
            }
            (
                SplitModuleIdentifier::Chunk { needed_by },
                SplitModuleIdentifier::Chunk { needed_by: theirs },
            ) => {
                needed_by.union_with(theirs);
            }
            (
                SplitModuleIdentifier::Chunk { needed_by },
                &SplitModuleIdentifier::Split { index: theirs, .. },
            ) => {
                needed_by.grow_and_insert(theirs);
            }
            (
                &mut SplitModuleIdentifier::Split { index: ours, .. },
                SplitModuleIdentifier::Chunk { needed_by: theirs },
            ) => {
                let mut needed_by = FixedBitSet::with_capacity(theirs.len().max(ours + 1));
                needed_by.union_with(theirs);
                needed_by.insert(ours);
                *self = SplitModuleIdentifier::Chunk { needed_by };
            }
            (
                &mut SplitModuleIdentifier::Split { index: ours, .. },
                &SplitModuleIdentifier::Split { index: theirs, .. },
            ) => {
                if ours == theirs {
                    return;
                }
                let mut needed_by = FixedBitSet::with_capacity(ours.max(theirs) + 1);
                needed_by.insert(ours);
                needed_by.insert(theirs);
                *self = SplitModuleIdentifier::Chunk { needed_by };
            }
        }
    }
}

/// The index of the output module that includes a symbol, for all symbols of the input.
#[derive(Debug, Default)]
pub struct SymbolOutputModules {
    ids: NodeIds,
    /// Indexes into [`SplitProgramInfo::output_modules`], indexed by [`NodeId`].
    modules: Vec<u32>,
}

impl SymbolOutputModules {
    const NOT_INCLUDED: u32 = u32::MAX;

    fn new(ids: NodeIds) -> Self {
        let modules = vec![Self::NOT_INCLUDED; ids.count()];
        Self { ids, modules }
    }

    fn set(&mut self, symbol: DepNode, output_module: usize) {
        self.modules[self.ids.id(symbol) as usize] = output_module as u32;
    }

    pub fn get(&self, symbol: DepNode) -> Option<usize> {
        let output_module = self.modules[self.ids.get(symbol)? as usize];
        (output_module != Self::NOT_INCLUDED).then_some(output_module as usize)
    }
}

#[derive(Debug, Default)]
pub struct SplitProgramInfo {
    pub output_modules: Vec<(SplitModuleIdentifier, OutputModuleInfo)>,
    pub split_points: Vec<SplitPoint>,
    pub split_names: Vec<String>,
    pub split_point_exports: HashSet<InputFuncId>,

    pub shared_deps: HashSet<DepNode>,
    pub symbol_output_module: SymbolOutputModules,
    /// A pseudo-unique identifier for the input file and options.
    /// We get better detection if this differs between compilations, but it should be derived from
    /// the input deterministically. Options can (and should) influence this if they lead to different
    /// output modules.
    pub canary_export_name: String,
    /// Related to [wasm-bindgen hack].
    /// wasm-bindgen replaces a part of cast-functions with an import. This import then gets its
    /// signature transformed in some cases in the externref pass. Hence, two things need to happen:
    /// - the replaced function must be in the main module (done by coloring it and its dependencies
    ///   with the main module).
    /// - an additional shim function needs to be used in the indirect_function_table instead of it,
    ///   because other modules expect the original signature.
    pub needs_shim_in_main: FixedBitSet,
    pub data_relocations: data::DataEmitInfo,
}

impl SplitProgramInfo {
    /// The name of the additional import included in split modules to verify at link time that they
    /// are loaded from the correct main module.
    pub fn canary_export_name(&self) -> &str {
        &self.canary_export_name
    }
    pub fn filestem(&self, identifier: &SplitModuleIdentifier, module_index: usize) -> String {
        match identifier {
            SplitModuleIdentifier::Main => unreachable!("main wasm filepath is handled separately"),
            &SplitModuleIdentifier::Split { index } => format!("split_{}", self.split_names[index]),
            SplitModuleIdentifier::Chunk { .. } => format!("chunk_{module_index}"),
        }
    }
    pub fn loader_name(&self, identifier: &SplitModuleIdentifier) -> String {
        match identifier {
            // MUST match the name in wasm_split_macros
            &SplitModuleIdentifier::Split { index } => {
                format!("__wasm_split_load_{}", self.split_names[index])
            }
            _ => unreachable!("only whole modules have a loader"),
        }
    }
}

/// A small number for a [`SplitModuleIdentifier`], see [`Palette`].
type Color = u32;

/// Numbers the distinct modules that symbols end up in.
///
/// Almost all symbols share their module with many others, so comparing and combining these
/// numbers replaces most of the work on the sets of splits.
struct Palette {
    modules: Vec<SplitModuleIdentifier>,
    colors: HashMap<SplitModuleIdentifier, Color>,
    mixed: HashMap<(Color, Color), Color>,
}

impl Palette {
    /// Not needed by any module.
    const NONE: Color = Color::MAX;
    const MAIN: Color = 0;

    fn new() -> Self {
        let main = SplitModuleIdentifier::Main;
        Self {
            modules: vec![main.clone()],
            colors: HashMap::from([(main, Self::MAIN)]),
            mixed: HashMap::new(),
        }
    }

    fn color_of(&mut self, module: SplitModuleIdentifier) -> Color {
        *self.colors.entry(module).or_insert_with_key(|module| {
            self.modules.push(module.clone());
            (self.modules.len() - 1) as Color
        })
    }

    /// The color of symbols that are needed by the modules of both colors.
    fn mix(&mut self, a: Color, b: Color) -> Color {
        if a == b {
            return a;
        }
        if a == Self::MAIN || b == Self::MAIN {
            return Self::MAIN;
        }
        let key = (a.min(b), a.max(b));
        if let Some(&mixed) = self.mixed.get(&key) {
            return mixed;
        }
        let mut module = self.modules[a as usize].clone();
        module.also_in(&self.modules[b as usize]);
        let mixed = self.color_of(module);
        self.mixed.insert(key, mixed);
        mixed
    }
}

struct DepGraphAnalysis<'g> {
    dep_graph: &'g DepGraph,
    wbg_rooting_deps: &'g [NodeId],
    scc_search: SccSearch<'g>,
    /// Indexed by [`SccId`]. Incomplete until [`Self::paint`] passes each color on to all
    /// dependencies.
    scc_colors: Vec<Color>,
    palette: Palette,
}

impl<'g> DepGraphAnalysis<'g> {
    fn new(dep_graph: &'g DepGraph, wbg_rooting_deps: &'g [NodeId]) -> Self {
        Self {
            dep_graph,
            wbg_rooting_deps,
            scc_search: SccSearch::new(dep_graph),
            scc_colors: vec![],
            palette: Palette::new(),
        }
    }

    fn explore(&mut self, roots: HashSet<DepNode>, color: SplitModuleIdentifier) -> Result<()> {
        let color = self.palette.color_of(color);
        for root in roots {
            let Some(id) = self.dep_graph.ids.get(root) else {
                bail!("Invalid root {root:?}, index out of range");
            };
            let scc = self.scc_search.explore(id);
            // The components found just now are all reachable from this root.
            self.scc_colors
                .resize(self.scc_search.component_count(), color);
            let scc_color = &mut self.scc_colors[scc as usize];
            *scc_color = self.palette.mix(*scc_color, color);
        }
        Ok(())
    }

    /// Returns the color of every node, and the modules of all colors.
    fn paint(self) -> (Vec<Color>, Vec<SplitModuleIdentifier>) {
        let Self {
            dep_graph,
            wbg_rooting_deps,
            scc_search,
            mut scc_colors,
            mut palette,
        } = self;
        let mut node_colors = vec![Palette::NONE; dep_graph.ids.count()];
        // In this order, everything that depends on a component comes before it.
        for scc in (0..scc_search.component_count() as SccId).rev() {
            let members = scc_search.members_of(scc);
            let mut color = scc_colors[scc as usize];
            if members
                .iter()
                .any(|&node| depends_on_any(dep_graph, node, wbg_rooting_deps))
            {
                color = Palette::MAIN;
            }
            for &node in members {
                node_colors[node as usize] = color;
                for &dependency in dep_graph.dependencies(node) {
                    let dep_scc = scc_search
                        .component_of(dependency)
                        .expect("dependencies are explored along with their dependents");
                    if dep_scc != scc {
                        let dep_color = &mut scc_colors[dep_scc as usize];
                        *dep_color = palette.mix(*dep_color, color);
                    }
                }
            }
        }
        (node_colors, palette.modules)
    }
}

/// `others` must be sorted.
fn depends_on_any(dep_graph: &DepGraph, node: NodeId, others: &[NodeId]) -> bool {
    let mut dependencies = dep_graph.dependencies(node);
    others.iter().any(|other| {
        let skipped = exponential_partition_point(dependencies, |dependency| dependency < other);
        dependencies = &dependencies[skipped..];
        dependencies.first() == Some(other)
    })
}

pub fn compute_split_modules(
    module: &InputModule,
    dep_graph: &DepGraph,
    split_points: Vec<SplitPoint>,
    cost_model: &CostModel,
    canary_hasher: Option<DefaultHasher>,
) -> Result<SplitProgramInfo> {
    let split_span = perf_span!("compute splits", module_count = field::Empty);
    let _perf_span = split_span.enter();

    let mut split_points_by_module: Vec<_> = get_split_points_by_module(&split_points)
        .into_iter()
        .collect();
    split_points_by_module.sort_unstable_by(|l, r| l.0.cmp(&r.0));

    trace!("split_points={split_points:?}");

    let split_func_map: HashMap<_, _> = split_points
        .iter()
        .map(|split_point| (split_point.import_func, split_point.export_func))
        .collect();

    let ids = dep_graph.ids;
    let mut wbg_rooting_deps: Vec<_> = wbg_rooting_funs(dep_graph, module)
        .into_iter()
        .map(|dep| ids.id(dep))
        .collect();
    wbg_rooting_deps.sort_unstable();

    // Determine reachable symbols (excluding main module symbols) for each
    // split module. Symbols may be reachable from more than one split module;
    // these symbols will be moved to a separate module.
    let perf_span = perf_span!("explore module", module = "<main>");
    let perf_span = perf_span.enter();
    let main_roots = get_main_module_roots(module, &split_points);
    let mut graph_analysis = DepGraphAnalysis::new(dep_graph, &wbg_rooting_deps);
    graph_analysis.explore(main_roots, SplitModuleIdentifier::Main)?;
    perf_span.exit();

    let mut program_info = SplitProgramInfo::default();
    for (module_index, (module_name, entry_points)) in split_points_by_module.iter().enumerate() {
        let perf_span = perf_span!("explore module", module = module_name);
        let _perf_span = perf_span.enter();
        let roots = get_split_roots(entry_points);
        let color = SplitModuleIdentifier::Split {
            index: module_index,
        };
        program_info.split_names.push(module_name.clone());
        graph_analysis.explore(roots, color)?;
    }

    // We "paint" each dependency with the modules it must be loaded in, then put them into that module
    // accordingly.
    let perf_span = perf_span!("paint dep nodes");
    let perf_span = perf_span.enter();
    let (mut node_colors, modules) = graph_analysis.paint();
    for &import in split_func_map.keys() {
        node_colors[ids.id(DepNode::Function(import)) as usize] = Palette::NONE;
    }
    let mut contents_by_color: Vec<OutputModuleInfo> = Vec::new();
    contents_by_color.resize_with(modules.len(), Default::default);
    // Ids have the same order as the nodes, so this leaves the symbols of each module sorted.
    for (id, &color) in node_colors.iter().enumerate() {
        if color != Palette::NONE {
            contents_by_color[color as usize]
                .included_symbols
                .push(ids.node(id as NodeId));
        }
    }
    let mut split_module_contents: HashMap<SplitModuleIdentifier, OutputModuleInfo> = modules
        .into_iter()
        .zip(contents_by_color)
        .filter(|(_, contents)| !contents.included_symbols.is_empty())
        .collect();
    perf_span.exit();
    // Merge shared chunks before deciding imports, so every later step sees the merged
    // modules.
    crate::merge::merge_chunks(module, &mut split_module_contents, cost_model);
    if let Some(main) = split_module_contents.get(&SplitModuleIdentifier::Main) {
        for node in &main.included_symbols {
            let DepNode::Function(func_id) = *node else {
                continue;
            };
            if depends_on_any(dep_graph, ids.id(*node), &wbg_rooting_deps) {
                program_info.needs_shim_in_main.grow_and_insert(func_id);
            }
        }
    }

    // Guarantee that we have a module for each declared on in the code (so that it doesn't get lost during emit).
    for (index, _) in split_points_by_module.iter().enumerate() {
        split_module_contents
            .entry(SplitModuleIdentifier::Split { index })
            .or_insert_with(|| {
                // An optimization pass can sometimes merge multiple exported functions across split modules, when
                // two modules end up doing "the same thing". In that case, a module might be completely empty, i.e.
                // not have an included symbols.
                // We still instantiate one, mainly because the loader must still exist. Often, in this case, a chunk
                // shared by all these "merged" modules contains most of the implementation which must still be loaded.
                // In any case, the loader is only on the javascript side.
                OutputModuleInfo {
                    is_empty: true,
                    ..OutputModuleInfo::default()
                }
            });
    }

    program_info.output_modules = split_module_contents.into_iter().collect();
    // We sort by split module here to get a stable assignment from split->output index
    // An unstable sort is sufficient, no two keys compare equal.
    program_info
        .output_modules
        .sort_unstable_by_key(|(identifier, _)| (*identifier).clone());
    split_span.record("module_count", program_info.output_modules.len());

    let perf_span = perf_span!("build reverse lookup");
    let perf_span = perf_span.enter();
    let mut symbol_output_module = SymbolOutputModules::new(ids);
    for (output_index, (_, info)) in program_info.output_modules.iter().enumerate() {
        for &symbol in info.included_symbols.iter() {
            symbol_output_module.set(symbol, output_index);
        }
    }
    perf_span.exit();

    // Now, check for each module which of its dependencies it needs to import from some other module.
    let perf_span = perf_span!("discover shared deps");
    let perf_span = perf_span.enter();
    let output_modules = program_info.output_modules.par_iter_mut().enumerate();
    output_modules.for_each(|(output_index, (_, out_module))| {
        if out_module.is_empty {
            return;
        }
        let needed_symbols = out_module
            .included_symbols
            .iter()
            .flat_map(|dep| dep_graph.dependencies(ids.id(*dep)))
            .map(|&dep| ids.node(dep))
            // We share two symbols always:
            // - memory 0 since no relocations for memories exist, and this is our main memory
            // - the indirect function table. We could track the need for this via usages of `TableIndex` relocations (and some other uses),
            //   but this almost always will be needed, anyway, so the analysis would be expensive for little optimization gain.
            //   Instead, we decide on imports of the indirect function table per module, but always export it (from the main module).
            .chain([module.main_memory(), module.indirect_function_table()]);
        for mut dep_to_check in needed_symbols {
            if let DepNode::Function(called_func_id) = &mut dep_to_check {
                // dependencies on module-entries are converted to their exposed impl
                if let Some(mapped_func_id) = split_func_map.get(called_func_id) {
                    *called_func_id = *mapped_func_id;
                }
            }
            // data symbols need no tracking for sharing, as long as they are defined
            // when needed, as they don't need to be imported or shimmed.
            if let DepNode::DataSymbol(_) = dep_to_check {
                continue;
            }
            let in_other_module = symbol_output_module.get(dep_to_check) != Some(output_index);
            if in_other_module {
                out_module.used_shared_deps.push(dep_to_check);
            }
        }
        out_module.used_shared_deps.sort_unstable();
        out_module.used_shared_deps.dedup();
    });
    for (_, out_module) in &program_info.output_modules {
        program_info
            .shared_deps
            .extend(&out_module.used_shared_deps);
    }
    perf_span.exit();
    program_info.symbol_output_module = symbol_output_module;

    for split_point in &split_points {
        program_info
            .shared_deps
            .insert(DepNode::Function(split_point.export_func));
        program_info
            .split_point_exports
            .insert(split_point.export_func);
    }
    program_info.split_points = split_points;

    let perf_span = perf_span!("data symbols");
    let perf_span = perf_span.enter();
    // Data symbols can overlap without dependencies between them, mostly due to string tail merging.
    // Hence, not every included symbol in a module should lead to data bytes in its segments.
    program_info.data_relocations = data::DataEmitInfo::build(module, &mut program_info)?;
    for (module_index, (_, output_module)) in program_info.output_modules.iter_mut().enumerate() {
        output_module.is_empty |= !module_defines_anything(
            module,
            output_module,
            &program_info.data_relocations,
            module_index,
        )
    }
    perf_span.exit();

    program_info.canary_export_name = if let Some(hasher) = canary_hasher {
        // once options impact the output module, these should be hashed too
        // TODO: hash outcome of merge for the canary to be differential against cost models.
        format!("__canary_{:x}", hasher.finish())
    } else {
        // should never land in the output
        "[canary disabled]".to_string()
    };
    Ok(program_info)
}

/// The fingerprint of the input for the canary, or `None` if there is no canary.
pub fn canary_hasher(module: &InputModule) -> Option<DefaultHasher> {
    if !module.options.debug_assertions {
        return None;
    }
    // This exact implementation can differ between different compilations of the CLI, specifically
    // between rust versions. That is fine and intended.
    let perf_span = perf_span!("canary fingerprint");
    let _perf_span = perf_span.enter();
    let mut hasher = DefaultHasher::new();
    hasher.write(env!("CARGO_PKG_VERSION").as_bytes()); // TODO: hasher.write_str(_) once that's stabilized
    hasher.write(module.raw);
    Some(hasher)
}

fn module_defines_anything(
    input_module: &InputModule,
    info: &OutputModuleInfo,
    data: &data::DataEmitInfo,
    output_module_index: usize,
) -> bool {
    let defines_function = info.included_symbols.iter().any(|dep| match dep {
        DepNode::Function(id) => *id >= input_module.imported_funcs.len(),
        _ => false,
    });
    defines_function || data.emits_data_in(input_module, output_module_index, info)
}

#[cfg(test)]
#[test]
fn test_missing_root_is_an_error() {
    let graph = DepGraph::of_functions(1, &[]);
    let mut analysis = DepGraphAnalysis::new(&graph, &[]);
    let mut explore = |root| analysis.explore(HashSet::from([root]), SplitModuleIdentifier::Main);
    assert!(explore(DepNode::Function(0)).is_ok());
    assert!(explore(DepNode::Function(1)).is_err());
    assert!(explore(DepNode::Table(0)).is_err());
}

#[cfg(test)]
#[test]
fn test_missing_symbol_is_in_no_output_module() {
    let mut output_modules = SymbolOutputModules::new(DepGraph::of_functions(2, &[]).ids);
    output_modules.set(DepNode::Function(0), 3);
    let modules = [0, 1, 2].map(|func| output_modules.get(DepNode::Function(func)));
    assert_eq!(modules, [Some(3), None, None]);
}
