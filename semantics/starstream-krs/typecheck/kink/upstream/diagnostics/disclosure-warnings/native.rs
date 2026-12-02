//! Project ordered diagnostics from both native source checker entry points.

use std::{error::Error, path::Path};

use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_modules, typecheck_program};

use super::fixture::{FIXTURE_ROOT, load_fixture};

pub(super) fn observe(inputs: &Value, repository: &Path) -> Result<Value, Box<dyn Error>> {
    let (entry, graph) = load_fixture(inputs, repository)?;
    let graph = graph.map_err(|errors| format!("cannot load disclosure fixture: {errors:?}"))?;
    let entry_id = graph
        .find_by_path(&entry)
        .ok_or("missing disclosure fixture entry")?;
    let module_name = |module| -> Result<&str, Box<dyn Error>> {
        Ok(graph
            .module(module)
            .abs_path
            .strip_prefix(FIXTURE_ROOT)?
            .to_str()
            .ok_or("non-UTF-8 disclosure fixture path")?)
    };

    let mut reports = Vec::new();
    if graph.modules().len() == 1 {
        let source = &graph.module(entry_id).source;
        let program = parse_program(source)
            .into_program()
            .ok_or("cannot parse disclosure fixture")?;
        let owner = module_name(entry_id)?;
        let (phase, diagnostics) = match typecheck_program(&program, TypecheckOptions::default()) {
            Ok(success) => (
                "accepted",
                success
                    .warnings
                    .iter()
                    .map(|warning| diagnostic("warning", owner, warning.warning_code().to_string()))
                    .collect(),
            ),
            Err(failure) => (
                "type-rejected",
                failure
                    .warnings
                    .iter()
                    .map(|warning| diagnostic("warning", owner, warning.warning_code().to_string()))
                    .chain(
                        failure.errors.iter().map(|error| {
                            diagnostic("error", owner, error.error_code().to_string())
                        }),
                    )
                    .collect(),
            ),
        };
        reports.push(report("main", phase, diagnostics));
    }

    let (phase, warnings, errors) = match typecheck_modules(&graph, TypecheckOptions::default()) {
        Ok(success) => ("accepted", success.warnings, Vec::new()),
        Err(failure) => ("type-rejected", failure.warnings, failure.errors),
    };
    let mut diagnostics = Vec::new();
    for (module, warning) in warnings {
        diagnostics.push(diagnostic(
            "warning",
            module_name(module)?,
            warning.warning_code().to_string(),
        ));
    }
    for (module, error) in errors {
        diagnostics.push(diagnostic(
            "error",
            module_name(module)?,
            error.error_code().to_string(),
        ));
    }
    reports.push(report("graph", phase, diagnostics));
    Ok(json!({ "reports": reports }))
}

fn report(facet: &str, phase: &str, diagnostics: Vec<Value>) -> Value {
    json!({ "facet": facet, "phase": phase, "diagnostics": diagnostics })
}

fn diagnostic(kind: &str, module: &str, code: String) -> Value {
    json!({ "kind": kind, "module": module, "code": code })
}
