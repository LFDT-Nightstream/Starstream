use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use std::path::PathBuf;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let args: Vec<_> = std::env::args_os().skip(1).map(PathBuf::from).collect();
    let [root, entry] = args.as_slice() else {
        return Err("expected workspace root and entry".into());
    };
    let root = root.canonicalize()?;
    let mut tracker = FileSystem::new();
    let (graph, entry_id) = ModuleGraph::from_entry(&mut tracker, entry)
        .map_err(|error| format!("load failed: {error:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|error| format!("check failed: {error:?}"))?;
    let compiled = starstream_to_wasm::compile_contract(&typed, entry_id);
    let mut diagnostics: Vec<Value> = Vec::new();
    for error in &compiled.errors {
        if error.message != "TODO: Component ABI for function with too many params" {
            return Err(format!("unexpected compile error: {error}").into());
        }
        let module = typed.module(error.module.ok_or("compile error has no source module")?);
        let range = error.span.into_range();
        let label = module
            .source
            .get(range.clone())
            .ok_or("invalid compile error range")?;
        diagnostics.push(json!({
            "kind": "too-many-flat-parameters",
            "module": module.abs_path.strip_prefix(&root)?.to_str().ok_or("invalid module path")?,
            "declaration": label,
            "range": [range.start, range.end],
        }));
    }
    if diagnostics.is_empty() && compiled.wasm.is_none() {
        return Err("compile returned no artifact and no diagnostic".into());
    }
    println!("{}", serde_json::to_string(&diagnostics)?);
    Ok(())
}
