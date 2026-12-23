use std::{
    collections::HashMap,
    mem,
    path::{Path, PathBuf},
};

use eyre::{Result, WrapErr};
use rayon::ThreadPoolBuilder;
use split_point::SplitModuleIdentifier;

mod dep_graph;
mod emit;
mod graph_utils;
mod js;
mod magic_constants;
mod merge;
mod options;
mod read;
mod reloc;
mod split_point;
mod tracing_support;
mod util;

pub use options::*;

use tracing::{dispatcher, subscriber::NoSubscriber};
use tracing_support::perf_span;
use util::instrument_once;

#[non_exhaustive]
pub struct SplitWasm {
    pub split_modules: Vec<PathBuf>,
    /// split -> dependency filestem
    /// e.g. `{ "foo": ["chunk_0", "foo"] }`
    pub prefetch_map: HashMap<String, Vec<String>>,
}

pub fn transform(opts: Options) -> Result<SplitWasm> {
    let dispatch = dispatcher::get_default(Clone::clone);
    let pool = ThreadPoolBuilder::new()
        .start_handler(move |_thread| {
            if dispatch.is::<NoSubscriber>()
                && dispatcher::get_default(|default| default.is::<NoSubscriber>())
            {
                return;
            }
            let guard = dispatcher::set_default(&dispatch);
            mem::forget(guard); // make it permanent for the thread lifetime
        })
        .build()?;
    pool.install(move || run_transform(opts))
}

fn run_transform(opts: Options) -> Result<SplitWasm> {
    let strictness = if opts.strict_tests {
        read::Strictness::IntegrationTesting
    } else {
        read::Strictness::Lenient
    };
    // (1) parse input
    let parse_span = perf_span!("parse");
    let parse_span = parse_span.enter();
    let module = crate::read::InputModule::parse(opts.input_wasm, strictness)?;
    parse_span.exit();
    if opts.verbose {
        module.reloc_info.print_relocs();
    }
    if let Some(cost_model) = &opts.cost_model {
        let () = cost_model.validate()?;
    }
    // (2) dependency analysis and decide on splits
    let deps_span = perf_span!("dependency-analysis");
    let deps_span = deps_span.enter();
    let (deps, canary_export_name) = rayon::join(
        instrument_once(|| dep_graph::get_dependencies(&module)),
        instrument_once(|| split_point::canary_export_name(&module)),
    );
    let deps = deps?;
    let split_points = split_point::get_split_points(&module)?;
    let default_cost_model;
    let cost_model = match &opts.cost_model {
        Some(model) => model,
        None => {
            default_cost_model = opts.default_cost_model();
            &default_cost_model
        }
    };
    let split_program_info = split_point::compute_split_modules(
        &module,
        &deps.graph,
        split_points,
        cost_model,
        canary_export_name,
    )?;
    deps_span.exit();

    if split_point::trace_enabled(opts.verbose) {
        for (name, split_deps) in split_program_info.output_modules.iter() {
            split_deps.print(format!("{:?}", name).as_str(), &module);
        }
    }
    // (3) compute and write the output modules, and compute the helper javascript
    std::fs::create_dir_all(opts.output_dir)?;
    let emit_span = perf_span!("emit");
    let emit_span = emit_span.enter();
    let link_module = opts.link_name;
    let emit_state = emit::EmitState::new(
        &opts,
        &module,
        &split_program_info,
        link_module,
        &deps.stub_fns,
    )?;
    let wasm_modules = || {
        emit::emit_modules(
            &split_program_info,
            &emit_state,
            |output_module_index, identifier, data| {
                let output_path = match identifier {
                    SplitModuleIdentifier::Main => opts.main_out_path.to_path_buf(),
                    _ => opts.output_dir.join(
                        split_program_info.filestem(identifier, output_module_index) + ".wasm",
                    ),
                };
                let write_span = perf_span!("write module");
                let _write_span = write_span.enter();
                std::fs::write(&output_path, &data)
                    .with_context(|| format!("Error emitting {:?}", identifier))?;
                Ok((identifier, output_path))
            },
        )
    };
    let js_link_module = || js::link_module(opts.main_module, &split_program_info, &emit_state);
    let (wasm_modules, js_link_module) = rayon::join(
        instrument_once(wasm_modules),
        instrument_once(js_link_module),
    );
    let wasm_modules = wasm_modules?;
    let js_link_module = js_link_module?;
    emit_span.exit();
    // (4) write the helper javascript
    let write_span = perf_span!("write");
    let write_span = write_span.enter();
    let split_modules = wasm_modules
        .into_iter()
        .filter(|(identifier, _)| !matches!(identifier, SplitModuleIdentifier::Main))
        .map(|(_, output_path)| output_path)
        .collect();
    let prefetch_map = js_link_module.emit(&opts.output_dir.join(Path::new(link_module)))?;
    write_span.exit();

    Ok(SplitWasm {
        split_modules,
        prefetch_map,
    })
}
