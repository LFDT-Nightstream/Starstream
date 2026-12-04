//! Observe native W0001 byte labels alongside ordered checker diagnostics.

use std::{error::Error, path::Path};

use miette::Diagnostic;
use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, TypecheckOptions, parse_program, typecheck_modules, typecheck_program};
use starstream_types::FileSystem;

type Result<T> = std::result::Result<T, Box<dyn Error>>;

fn diagnostic(kind: &str, module: &Path, result: &dyn Diagnostic) -> Result<Value> {
    let code = result.code().ok_or("Missing checker diagnostic code")?.to_string();
    let mut fact = json!({ "kind": kind, "module": module, "code": code });
    if kind == "warning" {
        if code != "W0001" {
            return Err(format!("Unexpected checker warning {code}").into());
        }
        let labels = result.labels().into_iter().flatten()
            .filter(|label| label.primary()).collect::<Vec<_>>();
        let [label] = labels.as_slice() else {
            return Err("Expected one native disclosure primary label".into());
        };
        fact["primary"] = json!({
            "module": module, "start": label.offset(), "end": label.offset() + label.len(),
        });
    }
    Ok(fact)
}

fn report(facet: &str, diagnostics: Vec<Value>) -> Value {
    let phase = if diagnostics.iter().any(|fact| fact["kind"] == "error") {
        "type-rejected"
    } else {
        "accepted"
    };
    json!({ "facet": facet, "phase": phase, "diagnostics": diagnostics })
}

fn main() -> Result<()> {
    let arguments = std::env::args_os().skip(1).collect::<Vec<_>>();
    let [root, entry] = arguments.as_slice() else {
        return Err("Usage: native-disclosure-labels <root> <entry>".into());
    };
    let root = Path::new(root).canonicalize()?;
    let entry = Path::new(entry).canonicalize()?;
    let (graph, entry_id) = ModuleGraph::from_entry(&mut FileSystem::new(), &entry)
        .map_err(|errors| format!("Expected parsed native modules: {errors:?}"))?;
    let mut reports = Vec::new();
    if graph.modules().len() == 1 {
        let source = &graph.module(entry_id).source;
        let program = parse_program(source).into_program().ok_or("Missing parsed program")?;
        let (warnings, errors) = match typecheck_program(&program, TypecheckOptions::default()) {
            Ok(success) => (success.warnings, Vec::new()),
            Err(failure) => (failure.warnings, failure.errors),
        };
        let module = entry.strip_prefix(&root)?;
        let diagnostics = warnings.iter().map(|warning| diagnostic("warning", module, warning))
            .chain(errors.iter().map(|error| diagnostic("error", module, error)))
            .collect::<Result<Vec<_>>>()?;
        reports.push(report("main", diagnostics));
    }
    let (warnings, errors) = match typecheck_modules(&graph, TypecheckOptions::default()) {
        Ok(success) => (success.warnings, Vec::new()),
        Err(failure) => (failure.warnings, failure.errors),
    };
    let diagnostics = warnings.iter().map(|(id, warning)| {
        diagnostic("warning", graph.module(*id).abs_path.strip_prefix(&root)?, warning)
    }).chain(errors.iter().map(|(id, error)| {
        diagnostic("error", graph.module(*id).abs_path.strip_prefix(&root)?, error)
    })).collect::<Result<Vec<_>>>()?;
    reports.push(report("graph", diagnostics));
    println!("{}", serde_json::to_string(&reports)?);
    Ok(())
}
