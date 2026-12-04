//! Run the pinned native compiler on the staged workspace.

use std::{error::Error, path::Path};

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;

fn main() -> Result<(), Box<dyn Error>> {
    let arguments = std::env::args_os().skip(1).collect::<Vec<_>>();
    let [entry, options @ ..] = arguments.as_slice() else {
        return Err("expected an entry file and optional workspace root".into());
    };
    let root = match options {
        [] => None,
        [root] => Some(Path::new(root).canonicalize()?),
        _ => return Err("expected at most one workspace root".into()),
    };
    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), Path::new(entry))
        .map_err(|errors| format!("Expected parsed module graph: {errors:?}"))?;
    let answer = match typecheck_modules(&graph, Default::default()) {
        Ok(_) if root.is_some() => json!({ "diagnostics": [] }),
        Ok(_) => json!({ "end": "final", "readings": [] }),
        Err(failure) => {
            if let Some(root) = root {
                let diagnostics = failure.errors.iter().map(|(module, error)| {
                    let module = graph.module(*module).abs_path.strip_prefix(&root)?;
                    Ok(json!({ "module": module, "code": error.error_code().name, "kind": "error" }))
                }).collect::<Result<Vec<_>, Box<dyn Error>>>()?;
                println!("{}", json!({ "diagnostics": diagnostics }));
                return Ok(());
            }
            let reasons = failure
                .errors
                .iter()
                .map(|(module, error)| {
                    let phase = if *module == entry {
                        "entry"
                    } else {
                        "dependency"
                    };
                    format!("type:{phase}:{}", error.error_code().name)
                })
                .collect::<Vec<_>>();
            json!({ "end": "rejected", "refused": { "reason": reasons.join("|") } })
        }
    };
    println!("{}", serde_json::to_string(&answer)?);
    Ok(())
}
