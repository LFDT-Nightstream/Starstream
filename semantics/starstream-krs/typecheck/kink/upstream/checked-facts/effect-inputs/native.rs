//! Project resolved effect facts from the pinned source checker.
use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_types::{
    FunctionExport, FunctionKind, FunctionType, NameId, StaticFunction, Type, TypedBlock,
    TypedDefinition, TypedExpr, TypedExprKind, TypedFunctionDef, TypedPattern, TypedStatement,
    TypedUtxoPart,
};

type Observation<T> = Result<T, Box<dyn Error>>;
type Effects = BTreeMap<NameId, Value>;

fn scalar(ty: &Type) -> Observation<String> {
    Ok(match ty {
        Type::Unit => "unit".into(),
        Type::Bool => "bool".into(),
        Type::Int(width) => format!("{width:?}").to_ascii_lowercase(),
        _ => return Err(format!("unsupported effect scalar type {}", ty.compact_display()).into()),
    })
}

fn effect(effects: &Effects, ty: &FunctionType) -> Observation<Value> {
    if let (FunctionKind::Raise, Some(StaticFunction::Named(id))) = (ty.kind, ty.callee.as_ref()) {
        return Ok(effects
            .get(id)
            .ok_or("unregistered effect declaration identity")?
            .clone());
    }
    Err("typed effect target lacks a resolved declaration identity".into())
}

fn signature(expr: &TypedExpr) -> Observation<&FunctionType> {
    if let Type::Function(ty) = &expr.ty {
        Ok(ty)
    } else {
        Err("expected a checked function target".into())
    }
}

fn expression(expr: &TypedExpr, effects: &Effects, facts: &mut Vec<Value>) -> Observation<()> {
    match &expr.kind {
        TypedExprKind::Call { callee, args }
        | TypedExprKind::Emit { callee, args }
        | TypedExprKind::Raise { callee, args } => {
            for arg in args {
                expression(&arg.node, effects, facts)?;
            }
            let signature = signature(&callee.node)?;
            if signature.kind == FunctionKind::Raise {
                facts.push(json!({
                    "kind": "raise", "effect": effect(effects, signature)?,
                    "arguments": args.iter().map(|arg| scalar(&arg.node.ty)).collect::<Observation<Vec<_>>>()?,
                    "result": scalar(&expr.ty)?,
                }));
            }
        }
        TypedExprKind::Grouping(value) => expression(&value.node, effects, facts)?,
        TypedExprKind::Binary { left, right, .. } => {
            expression(&left.node, effects, facts)?;
            expression(&right.node, effects, facts)?;
        }
        TypedExprKind::ScopedName { .. }
        | TypedExprKind::Literal(_)
        | TypedExprKind::Yield { .. } => {}
        other => {
            return Err(
                format!("unexpected expression in scoped checked effect input: {other:?}").into(),
            );
        }
    }
    Ok(())
}

fn block(current: &TypedBlock, effects: &Effects) -> Observation<Vec<Value>> {
    let mut facts = Vec::new();
    for statement in &current.statements {
        match statement {
            TypedStatement::TryWith {
                subject,
                effects: handlers,
            } => {
                let mut clauses = Vec::new();
                for handler in handlers {
                    let ty = &handler.ty;
                    if handler.params.len() != ty.params.len() {
                        return Err("checked handler binding arity disagrees with target".into());
                    }
                    let bindings = handler
                        .params
                        .iter()
                        .zip(&ty.params)
                        .map(|(pattern, ty)| {
                            let TypedPattern::Binding(name) = pattern else {
                                return Err("expected a scalar handler binder".into());
                            };
                            Ok(json!({"name": name.as_str(), "type": scalar(&ty.ty)?}))
                        })
                        .collect::<Observation<Vec<_>>>()?;
                    clauses.push(json!({
                        "effect": effect(effects, ty)?, "bindings": bindings,
                        "result": scalar(&ty.result)?, "body_result": scalar(handler.body.ty())?,
                        "body": block(&handler.body, effects)?,
                    }));
                }
                facts.push(json!({"kind": "try", "subject": block(subject, effects)?, "handlers": clauses}));
            }
            TypedStatement::VariableDeclaration {
                value,
                else_branch: None,
                ..
            }
            | TypedStatement::Expression(value) => expression(&value.node, effects, &mut facts)?,
            TypedStatement::Return(value) => {
                if let Some(value) = value {
                    expression(&value.node, effects, &mut facts)?;
                }
                facts.push(json!({"kind": "return", "result": scalar(value.as_ref().map_or(&Type::Unit, |value| &value.node.ty))?}));
                return Ok(facts);
            }
            other => {
                return Err(format!(
                    "unexpected statement in scoped checked effect input: {other:?}"
                )
                .into());
            }
        }
    }
    if let Some(tail) = &current.tail_expression {
        expression(&tail.node, effects, &mut facts)?;
    }
    Ok(facts)
}

fn routine(fun: &TypedFunctionDef, role: &str, effects: &Effects) -> Observation<Value> {
    Ok(json!({"role": role, "name": fun.name.as_str(), "body": block(&fun.body, effects)?}))
}

fn observe(source: &str) -> Observation<Value> {
    let parsed = parse_program(source);
    if !parsed.errors().is_empty() {
        return Err(format!("native parsing failed: {:?}", parsed.errors()).into());
    }
    let checked = typecheck_program(
        parsed.program().ok_or("no native program")?,
        TypecheckOptions::default(),
    )
    .map_err(|failure| format!("native checking failed: {:?}", failure.errors))?;
    let mut effects = BTreeMap::new();
    let mut declarations = Vec::new();
    for item in &checked.program.definitions {
        if let TypedDefinition::Abi(abi) = item {
            for decl in abi
                .functions
                .iter()
                .filter(|decl| decl.ty.kind == FunctionKind::Raise)
            {
                let identity = json!({"abi": abi.ty.name.as_str().to_ascii_lowercase(), "name": decl.name.as_str().to_ascii_lowercase()});
                effects.insert(decl.id, identity.clone());
                declarations.push(json!({
                    "effect": identity, "result": scalar(&decl.ty.result)?,
                    "parameters": decl.ty.params.iter().map(|parameter| {
                        Ok(json!({"name": parameter.name.as_str(), "type": scalar(&parameter.ty)?}))
                    }).collect::<Observation<Vec<_>>>()?,
                }));
            }
        }
    }
    let mut owners = Vec::new();
    let mut test_index = 0;
    for item in &checked.program.definitions {
        match item {
            TypedDefinition::Abi(_) => {}
            TypedDefinition::Function(fun) => {
                let role = match fun.export {
                    None => "helper",
                    Some(FunctionExport::Script) => "script",
                    _ => return Err("unexpected top-level callable role".into()),
                };
                owners.push(routine(fun, role, &effects)?);
            }
            TypedDefinition::Test(test) => {
                owners.push(json!({"role": "test", "index": test_index, "body": block(&test.body, &effects)?}));
                test_index += 1;
            }
            TypedDefinition::Utxo(utxo) => {
                for part in &utxo.parts {
                    if let TypedUtxoPart::AbiImpl { abi, parts, .. } = part {
                        for method in parts {
                            let mut fact = routine(method, "utxo-method", &effects)?;
                            fact["utxo"] = json!(utxo.name.as_str());
                            fact["abi"] = json!(abi.name.as_str());
                            owners.push(fact);
                        }
                    }
                }
            }
            other => {
                return Err(format!(
                    "unexpected definition in scoped checked effect input: {other:?}"
                )
                .into());
            }
        }
    }
    Ok(json!({"declarations": declarations, "owners": owners}))
}

fn main() -> Observation<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    println!("{}", observe(&source)?);
    Ok(())
}
