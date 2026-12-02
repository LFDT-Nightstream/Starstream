//! Project module resolution before typechecking, using fixture-relative paths.

use std::error::Error;
use std::path::Path;

use serde_json::{Value, json};
use starstream_compiler::module_graph::ModuleContents;
use starstream_compiler::ModuleGraphError;

use super::diagnostics::{FIXTURE_ROOT, load_fixture};

fn relative(path: &Path) -> String {
    path.strip_prefix(FIXTURE_ROOT).unwrap_or(path).to_string_lossy().into_owned()
}

fn diagnostic(error: &ModuleGraphError) -> Value {
    let site = error.import_site().map(|(module, _)| module.index());
    match error {
        ModuleGraphError::Io { path, .. } =>
            json!({"kind": "read", "path": relative(path), "importer": site}),
        ModuleGraphError::NonRelativePath { path, .. } =>
            json!({"kind": "non-relative", "path": path, "importer": site}),
        ModuleGraphError::UnknownExtension { path, .. } =>
            json!({"kind": "unknown-extension", "path": relative(path), "importer": site}),
        ModuleGraphError::Cycle { chain } =>
            json!({"kind": "cycle", "chain": chain.iter().map(|(_, path, _)| relative(path)).collect::<Vec<_>>()}),
        ModuleGraphError::Parse { source, .. } =>
            json!({"kind": "parse", "path": relative(Path::new(source.name()))}),
    }
}

pub(super) fn observe(inputs: &Value) -> Result<Value, Box<dyn Error>> {
    let (entry_path, graph) = load_fixture(inputs)?;
    let cells = match graph {
        Ok(graph) => {
            let entry = graph.find_by_path(&entry_path).ok_or("fixture entry absent")?;
            let path_of = |id| relative(&graph.module(id).abs_path);
            let mut modules = serde_json::Map::new();
            for module in graph.modules() {
                let summary = if let ModuleContents::Wasm(bytes) = &module.contents {
                    json!({"wasm": {"$hex": hex::encode(bytes)}})
                } else {
                    let imports = graph.edges_of(module.id).iter().map(|edge| path_of(edge.target)).collect::<Vec<_>>();
                    json!({"declares_contract": module.declares_contract(), "imports": imports})
                };
                modules.insert(path_of(module.id), summary);
            }
            let mut contract_entries = graph.contract_entries().iter().copied().map(path_of).collect::<Vec<_>>();
            contract_entries.sort_unstable();
            let mut reachable = graph.reachable_from(entry).into_iter().map(path_of).collect::<Vec<_>>();
            reachable.sort_unstable();
            json!({
                "outcome": "resolved",
                "modules": modules,
                "entries": contract_entries,
                "topological_order": graph.topo_order().iter().copied().map(path_of).collect::<Vec<_>>(),
                "reachable_from_entry": reachable,
            })
        }
        Err(errors) => json!({
            "outcome": "rejected",
            "diagnostics": errors.iter().map(diagnostic).collect::<Vec<_>>(),
        }),
    };
    Ok(json!({"end": "final", "cells": cells, "readings": []}))
}

pub(super) fn snapshot(inputs: &Value) -> Result<Value, Box<dyn Error>> {
    let (_, graph) = load_fixture(inputs)?;
    let graph = graph.map_err(|errors| format!("could not load workspace: {errors:?}"))?;
    let mut edges = serde_json::Map::new();
    for module in graph.modules() {
        let imports = graph.edges_of(module.id);
        if !imports.is_empty() {
            let imports = imports.iter().map(|edge| {
                let span = edge.span.into_range();
                json!({ "definition": edge.def_index, "target": edge.target.index(), "span": [span.start, span.end] })
            }).collect::<Vec<_>>();
            edges.insert(module.id.index().to_string(), json!(imports));
        }
    }
    Ok(json!({
        "end": "final",
        "cells": {
            "module_count": graph.modules().len(),
            "topological_order": graph.topo_order().iter().map(|id| id.index()).collect::<Vec<_>>(),
            "contract_entries": graph.contract_entries().iter().map(|id| id.index()).collect::<Vec<_>>(),
            "edges": edges,
        },
        "readings": [],
    }))
}
