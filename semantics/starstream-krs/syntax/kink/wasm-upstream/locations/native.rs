use serde_json::json;
use starstream_compiler::{ModuleGraph, module_graph::ModuleContents};
use starstream_types::{AbiPart, Definition, FileSystem, FunctionExport, Span};
use std::{error::Error, path::Path};

fn range(span: Span) -> [usize; 2] {
    [span.start, span.end]
}

fn main() -> Result<(), Box<dyn Error>> {
    let args = std::env::args_os().skip(1).collect::<Vec<_>>();
    let [entry] = args.as_slice() else {
        return Err("Usage: native-ast-spans <entry>".into());
    };
    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), Path::new(entry))
        .map_err(|errors| format!("Expected native source AST: {errors:?}"))?;
    let ModuleContents::Starstream(program) = &graph.module(entry).contents else {
        return Err("Expected Starstream source module".into());
    };
    let declarations: Vec<_> = program
        .definitions
        .iter()
        .filter_map(|definition| match &definition.node {
            Definition::Function(function) => {
                let kind = if matches!(function.export, Some(FunctionExport::Script)) {
                    "Coordinator"
                } else {
                    "Helper"
                };
                let parameter_names: Vec<_> = function
                    .params
                    .iter()
                    .map(|param| range(param.name.span))
                    .collect();
                Some(json!({
                    "kind": kind,
                    "name": function.name.name,
                    "identifier": range(function.name.span),
                    "declaration": range(definition.span),
                    "parameterNames": parameter_names,
                }))
            }
            Definition::Abi(abi) => {
                let methods: Vec<_> = abi.parts.iter().filter_map(|part| {
                    let AbiPart::FnDecl(method) = part else { return None };
                    Some(json!({ "name": method.name.name, "identifier": range(method.name.span) }))
                }).collect();
                Some(json!({
                    "kind": "Abi",
                    "name": abi.name.name,
                    "identifier": range(abi.name.span),
                    "declaration": range(definition.span),
                    "parameterNames": [],
                    "methods": methods,
                }))
            }
            _ => None,
        })
        .collect();
    serde_json::to_writer(std::io::stdout().lock(), &declarations)?;
    Ok(())
}
