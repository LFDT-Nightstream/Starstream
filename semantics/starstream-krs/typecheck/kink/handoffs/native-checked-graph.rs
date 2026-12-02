//! Project the native checked artifact for the shared module handoff cases.

use std::error::Error;
use std::path::Path;

use miette::Diagnostic;
use serde_json::{Value, json};
use starstream_compiler::typecheck::{TypedModuleContents, TypedModuleGraph};
use starstream_compiler::{TypecheckOptions, typecheck_modules};
use starstream_types::typed_ast::{
    TypedDefinition, TypedExpr, TypedExprKind, TypedPattern, TypedProgram, TypedStatement,
};
use starstream_types::{FunctionExport, Literal, ModuleId, Type};

use super::fixture::{FIXTURE_ROOT, load_fixture};

fn path_of(graph: &TypedModuleGraph, id: ModuleId) -> String {
    let path = &graph.module(id).abs_path;
    path.strip_prefix(FIXTURE_ROOT)
        .unwrap_or(path)
        .to_string_lossy()
        .into_owned()
}

fn type_name(ty: &Type) -> String {
    ty.compact_display().to_string()
}

fn program(graph: &TypedModuleGraph, id: ModuleId) -> Result<&TypedProgram, Box<dyn Error>> {
    match &graph.module(id).contents {
        TypedModuleContents::Starstream(program) => Ok(program),
        _ => Err("expected a checked Starstream module".into()),
    }
}

fn links(graph: &TypedModuleGraph) -> Result<Vec<Value>, Box<dyn Error>> {
    let mut links = Vec::new();
    for &id in &graph.topo_order {
        for definition in &program(graph, id)?.definitions {
            let TypedDefinition::Import(import) = definition else {
                continue;
            };
            let target = import.module.ok_or("expected a file-backed import")?;
            for item in &import.items {
                let Type::Function(signature) = &item.ty else {
                    return Err("expected a callable import".into());
                };
                let kind = program(graph, target)?
                    .definitions
                    .iter()
                    .find_map(|definition| match definition {
                        TypedDefinition::Function(function) if function.name == item.imported => {
                            Some(match function.export {
                                Some(FunctionExport::Script) if graph.contract_entries.contains(&target) => "coordinator",
                                Some(FunctionExport::Script) => "helper",
                                None => "helper",
                                _ => "other",
                            })
                        }
                        _ => None,
                    })
                    .ok_or("imported callable not declared in target module")?;
                links.push(json!({ "Link": {
                    "importer": path_of(graph, id),
                    "local": item.local.name,
                    "module": path_of(graph, target),
                    "kind": kind,
                    "name": item.imported.name,
                    "parameters": signature.params.iter().map(|param| type_name(&param.ty)).collect::<Vec<_>>(),
                    "result": type_name(&signature.result),
                    "capabilities": [],
                }}));
            }
        }
    }
    Ok(links)
}

fn expression(expr: &TypedExpr, links: &[Value], importer: &str) -> Result<Value, Box<dyn Error>> {
    let ty = type_name(&expr.ty);
    match &expr.kind {
        TypedExprKind::Binary { op, left, right } => Ok(json!({ "Binary": {
            "op": op.as_str(), "ty": ty,
            "left": expression(&left.node, links, importer)?, "right": expression(&right.node, links, importer)?,
        }})),
        TypedExprKind::Call { callee, args } => {
            let TypedExprKind::ScopedName { name, .. } = &callee.node.kind else {
                return Err("expected a resolved name at the call site".into());
            };
            let name = name
                .iter()
                .map(|id| id.name.as_str())
                .collect::<Vec<_>>()
                .join("::");
            let link = links
                .iter()
                .map(|value| &value["Link"])
                .find(|link| link["importer"] == importer && link["local"] == name)
                .ok_or_else(|| format!("initializer call target {name} has no resolved import"))?;
            let arguments = args
                .iter()
                .map(|arg| expression(&arg.node, links, importer))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(json!({ "Call": {
                "name": link["name"], "module": link["module"], "kind": link["kind"], "ty": ty, "arguments": arguments,
            }}))
        }
        TypedExprKind::ScopedName { name, .. } if name.len() == 1 => {
            Ok(json!({ "Reference": { "name": name[0].name, "ty": ty }}))
        }
        TypedExprKind::Literal(Literal::Integer(value)) => {
            let value = i64::try_from(value.value().ok_or("invalid integer literal")?)?;
            Ok(json!({ "Integer": { "value": value, "ty": ty }}))
        }
        other => {
            Err(format!("unsupported expression in checked handoff projection: {other:?}").into())
        }
    }
}

fn first_initializer(
    program: &TypedProgram,
    links: &[Value],
    importer: &str,
) -> Result<Value, Box<dyn Error>> {
    let body = program
        .definitions
        .iter()
        .find_map(|definition| match definition {
            TypedDefinition::Function(function) if function.name.name == "run" => {
                Some(&function.body)
            }
            _ => None,
        })
        .ok_or("expected a run function in the fixture")?;
    let value = body
        .statements
        .iter()
        .find_map(|statement| match statement {
            TypedStatement::VariableDeclaration {
                pattern: TypedPattern::Binding(name),
                value,
                ..
            } if name.name == "first" => Some(&value.node),
            _ => None,
        })
        .ok_or("expected the first initializer in run")?;
    expression(value, links, importer)
}

pub(super) fn observe(inputs: &Value, repository: &Path) -> Result<Value, Box<dyn Error>> {
    let (entry_path, sources) = load_fixture(inputs, repository)?;
    let sources = sources
        .map_err(|errors| format!("could not load checked handoff workspace: {errors:?}"))?;
    let entry = sources
        .find_by_path(&entry_path)
        .ok_or("fixture entry missing")?;
    let typed = match typecheck_modules(&sources, TypecheckOptions::default()) {
        Ok(typed) => typed,
        Err(failure) => {
            let diagnostics = failure
                .errors
                .iter()
                .map(|(_, error)| {
                    error
                        .code()
                        .map(|code| code.to_string())
                        .ok_or("native type error has no diagnostic code")
                })
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(json!({ "end": "final", "cells": {
                "outcome": "type-rejected",
                "diagnostics": diagnostics,
                "entries": [],
                "links": [],
                "initializer": "Absent",
            }, "readings": [] }));
        }
    };
    let mut entries = typed
        .contract_entries()
        .map(|id| path_of(&typed, id))
        .collect::<Vec<_>>();
    entries.sort_unstable();
    let links = links(&typed)?;
    Ok(json!({ "end": "final", "cells": {
        "outcome": "accepted",
        "diagnostics": [],
        "entries": entries,
        "links": links,
        "initializer": first_initializer(program(&typed, entry)?, &links, &path_of(&typed, entry))?,
    }, "readings": [] }))
}
