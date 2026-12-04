use std::collections::BTreeMap;
use std::path::Path;

use miette::Diagnostic;
use serde_json::{Value, json};
use starstream_compiler::typecheck::{TypeErrorKind, TypedModuleContents};
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_types::{FileSystem, FunctionKind, StaticFunction, Type, TypedDefinition, TypedExprKind, TypedStatement};

fn observe(root: &Path) -> Result<Value, Box<dyn std::error::Error>> {
    let absolute = root.canonicalize()?;
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &absolute)
        .map_err(|error| format!("native graph loader: {error:?}"))?;
    let checked = match typecheck_modules(&graph, TypecheckOptions::default()) {
        Ok(checked) => checked,
        Err(failure) => return Ok(json!({
            "outcome":"rejected",
            "diagnostics":failure.errors.iter().map(|(id,error)| {
                let name = match &**error {
                    TypeErrorKind::FunctionAlreadyDefined { name }
                    | TypeErrorKind::NamespaceAlreadyDefined { name }
                    | TypeErrorKind::TypeAlreadyDefined { name } => Some(name.as_str()),
                    _ => None,
                };
                json!({
                    "module":graph.module(*id).abs_path.strip_prefix(&absolute).unwrap().to_str(),
                    "code": error.code().map(|code| code.to_string()),
                    "name": name,
                })
            }).collect::<Vec<_>>(),
        })),
    };

    let mut members = BTreeMap::new();
    let mut entry = None;
    for module in &checked.modules {
        let id = module.abs_path.strip_prefix(&absolute)?.to_str().ok_or("module path")?;
        let TypedModuleContents::Starstream(program) = &module.contents else { continue };
        for definition in &program.definitions {
            match definition {
                TypedDefinition::Abi(abi) => {
                    for member in &abi.functions {
                        let role = match member.ty.kind {
                            FunctionKind::Emit => "event",
                            FunctionKind::Raise => "effect",
                            _ => continue,
                        };
                        members.insert(member.id,json!({
                            "module":id, "abi":abi.ty.name.as_str(), "member":member.name.as_str(), "role":role,
                        }));
                    }
                }
                TypedDefinition::Function(script) if id == "main.star" && script.name.as_str() == "run" => {
                    entry = Some(&script.body);
                }
                _ => {}
            }
        }
    }

    let mut targets = Vec::new();
    let mut variants = Vec::new();
    for statement in &entry.ok_or("missing checked entry body")?.statements {
        let expr = match statement {
            TypedStatement::Expression(expr) | TypedStatement::VariableDeclaration { value: expr, .. } => &expr.node,
            _ => continue,
        };
        match &expr.kind {
            TypedExprKind::Call { callee, .. } | TypedExprKind::Emit { callee, .. } | TypedExprKind::Raise { callee, .. } => {
                let Type::Function(signature) = &callee.node.ty else { return Err("missing checked signature".into()) };
                if !matches!(signature.kind, FunctionKind::Emit | FunctionKind::Raise) { continue; }
                let Some(StaticFunction::Named(id)) = signature.callee else { return Err("missing declaration identity".into()) };
                targets.push(members.get(&id).ok_or("missing provider ABI member")?.clone());
            }
            TypedExprKind::ScopedName { constant: Some(discriminant), .. } => {
                let Type::Enum(ty) = &expr.ty else { continue };
                let selected = ty.variants.get(*discriminant).ok_or("missing enum variant")?;
                variants.push(json!({"type":ty.name.as_str(),"member":selected.name.as_str(),"index":discriminant}));
            }
            _ => {}
        }
    }
    Ok(json!({"outcome":"accepted","targets":targets,"variants":variants}))
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let root = std::env::args_os().nth(1).ok_or("expected a source workspace path")?;
    serde_json::to_writer(std::io::stdout(), &observe(Path::new(&root))?)?;
    Ok(())
}
