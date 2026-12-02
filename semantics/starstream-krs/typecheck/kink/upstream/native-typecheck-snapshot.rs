//! Preserve the original diagnostics and inference traces from the native typechecker suite.

use std::error::Error;

use miette::{GraphicalReportHandler, GraphicalTheme, NamedSource, Report};
use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_compiler::typecheck::TypedModuleContents;

use super::diagnostics::load_fixture;

pub(super) fn observe(inputs: &Value) -> Result<Value, Box<dyn Error>> {
    let source = inputs["pgm"]["$text"].as_str().ok_or("missing Starstream source")?;
    let named = NamedSource::new("test.star", source.to_owned()).with_language("starstream");
    let parsed = parse_program(source);
    let (phase, reports): (_, Vec<Report>) = if !parsed.errors().is_empty() {
        ("parse-rejected", parsed.errors.into_iter().map(Report::new).collect())
    } else {
        let program = parsed.into_program().ok_or("parser produced no program")?;
        match typecheck_program(&program, TypecheckOptions { capture_traces: true }) {
            Ok(success) if success.warnings.is_empty() => {
                return Ok(snapshot("accepted", &success.display_traces().to_string()));
            }
            Ok(success) => ("accepted", success.warnings.into_iter().map(Report::new).collect()),
            Err(failure) => (
                "type-rejected",
                failure.warnings.into_iter().map(Report::new)
                    .chain(failure.errors.into_iter().map(Report::new)).collect(),
            ),
        }
    };

    let handler = GraphicalReportHandler::new_themed(GraphicalTheme::none()).with_links(false);
    let mut rendered = String::new();
    for report in reports {
        let report = report.with_source_code(named.clone());
        let mut diagnostic = String::new();
        handler.render_report(&mut diagnostic, report.as_ref())?;
        rendered.push_str(diagnostic.trim_end_matches('\n'));
        rendered.push('\n');
    }
    Ok(snapshot(phase, &rendered))
}

fn snapshot(phase: &str, rendered: &str) -> Value {
    json!({
        "end": "final",
        "cells": { "phase": phase, "rendered": rendered.trim_end() },
        "readings": [],
    })
}

pub(super) fn observe_module(inputs: &Value) -> Result<Value, Box<dyn Error>> {
    let (entry_path, graph) = load_fixture(inputs)?;
    let graph = graph.map_err(|errors| format!("could not load module: {errors:?}"))?;
    let entry = graph.find_by_path(&entry_path).ok_or("fixture entry missing")?;
    let typed = match starstream_compiler::typecheck_modules(
        &graph,
        TypecheckOptions { capture_traces: true },
    ) {
        Ok(typed) => typed,
        Err(failure) => {
            let named = inputs["workspace"].as_bool().unwrap_or(false);
            let handler = GraphicalReportHandler::new_themed(GraphicalTheme::none()).with_links(false);
            let mut diagnostics = String::new();
            for (module, error) in failure.errors {
                let report = Report::new(error);
                let report = if named {
                    report.with_source_code(graph.source(module))
                } else {
                    report.with_source_code(graph.module(entry).source.clone())
                };
                handler.render_report(&mut diagnostics, report.as_ref())?;
            }
            return Ok(snapshot("type-rejected", &diagnostics));
        }
    };
    let TypedModuleContents::Starstream(program) = &typed.module(entry).contents else {
        return Err("expected typed Starstream source".into());
    };
    Ok(json!({
        "end": "final",
        "cells": {
            "inference": typed.display_traces().to_string().trim_end(),
            "typed_ast": format!("{program:#?}"),
        },
        "readings": [],
    }))
}
