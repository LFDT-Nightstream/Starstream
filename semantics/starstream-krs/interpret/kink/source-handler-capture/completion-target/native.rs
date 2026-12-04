//! Observe source checking and ordinary Wasm lowering separately.

use std::{error::Error, path::Path};

use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;

fn main() -> Result<(), Box<dyn Error>> {
    let filename = std::env::args_os()
        .nth(1)
        .ok_or("missing Starstream source path")?;
    let path = Path::new(&filename).canonicalize()?;
    let root = path.parent().ok_or("missing source directory")?;
    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), &path)
        .map_err(|errors| format!("source parsing failed: {errors:?}"))?;
    let module_name = |id| graph.module(id).abs_path.strip_prefix(root);
    let (checker, lowering) = match typecheck_modules(&graph, Default::default()) {
        Ok(checked) => {
            let diagnostics = checked.warnings.iter().map(|(module, warning)| {
                Ok(json!({"kind":"warning", "module":module_name(*module)?, "code":warning.warning_code().to_string()}))
            }).collect::<Result<Vec<Value>, Box<dyn Error>>>()?;
            let output = starstream_to_wasm::compile_contract(&checked, entry);
            let errors = output
                .errors
                .iter()
                .map(|error| {
                    let module = error.module.ok_or("contract diagnostic has no module")?;
                    Ok(json!({
                        "message": error.message,
                        "module": module_name(module)?,
                        "start": error.span.start,
                        "end": error.span.end,
                    }))
                })
                .collect::<Result<Vec<Value>, Box<dyn Error>>>()?;
            let phase = if !errors.is_empty() {
                "rejected"
            } else if output.wasm.is_some() {
                "compiled"
            } else {
                return Err("lowering returned neither Wasm nor diagnostics".into());
            };
            (
                json!({"phase":"accepted", "diagnostics":diagnostics}),
                json!({"phase":phase, "errors":errors}),
            )
        }
        Err(failure) => {
            let mut diagnostics = Vec::new();
            for (module, warning) in failure.warnings {
                diagnostics.push(json!({"kind":"warning", "module":module_name(module)?, "code":warning.warning_code().to_string()}));
            }
            for (module, error) in failure.errors {
                diagnostics.push(json!({"kind":"error", "module":module_name(module)?, "code":error.error_code().name}));
            }
            (
                json!({"phase":"type-rejected", "diagnostics":diagnostics}),
                json!({"phase":"not-reached", "errors":[]}),
            )
        }
    };
    println!("{}", json!({"checker":checker, "lowering":lowering}));
    Ok(())
}
