//! Structured diagnostics from the native module checker.

use std::{error::Error, path::Path};

use serde_json::{Value, json};
use starstream_compiler::{typecheck::TypeErrorKind, typecheck_modules};
use starstream_types::{Type, UnaryOp};

use super::diagnostics::{FIXTURE_ROOT, load_fixture};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Projection {
    ModuleImports,
    ModuleRecovery,
}

pub fn observe(inputs: &Value, projection: Projection) -> Result<Value, Box<dyn Error>> {
    let (_, graph) = load_fixture(inputs)?;
    let graph = graph.map_err(|_| "expected a parsed module graph")?;
    let failure = match typecheck_modules(&graph, Default::default()) {
        Err(failure) => failure,
        Ok(_) if projection == Projection::ModuleRecovery => return Ok(answer(Vec::new())),
        Ok(_) => return Err("the native checker accepted a diagnostic fixture".into()),
    };
    let root = Path::new(FIXTURE_ROOT);
    let mut observations = Vec::new();
    for (id, error) in failure.errors {
        let module = graph.module(id).abs_path.strip_prefix(root)?;
        let issue = match &*error {
            TypeErrorKind::ReturnMismatch { .. } if projection == Projection::ModuleRecovery => {
                observations.push(json!({ "Body": { "module": module, "reason": "return-mismatch" } }));
                continue;
            }
            TypeErrorKind::UnaryMismatch {
                op: UnaryOp::Negate,
                found: Type::Int(width),
            } if projection == Projection::ModuleRecovery && !width.is_signed() => {
                observations.push(json!({ "Body": { "module": module, "reason": "unsigned-negation" } }));
                continue;
            }
            TypeErrorKind::UnknownNamespace { name } => {
                observations.push(json!({ "UnknownNamespace": { "module": module, "name": name } }));
                continue;
            }
            TypeErrorKind::UnknownImportFunction { name, .. } => {
                json!({ "UnknownImportName": { "name": name } })
            }
            TypeErrorKind::NamespaceAlreadyDefined { name } => {
                json!({ "NamespaceAlreadyDefined": { "name": name } })
            }
            TypeErrorKind::TypeAlreadyDefined { name } => {
                json!({ "TypeAlreadyDefined": { "name": name } })
            }
            other if projection == Projection::ModuleRecovery => {
                return Err(format!("unobserved native module recovery diagnostic {other:?}").into());
            }
            _ => continue,
        };
        observations.push(json!({ "Import": { "module": module, "issue": issue } }));
    }
    if observations.is_empty() {
        return Err("native checker reported no observed diagnostic".into());
    }
    Ok(answer(observations))
}

fn answer(diagnostics: Vec<Value>) -> Value {
    json!({ "end": "final", "cells": { "diagnostics": diagnostics }, "readings": [] })
}
