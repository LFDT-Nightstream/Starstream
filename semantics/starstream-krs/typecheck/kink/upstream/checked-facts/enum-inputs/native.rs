//! Observe enum declarations and resolved constructor arguments in the pinned checker.
use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_types::{
    EnumType, EnumVariantKind, FunctionExport, FunctionType, Literal, NameId, StaticFunction, Type,
    TypedBlock, TypedDefinition, TypedExpr, TypedExprKind, TypedFunctionDef, TypedStatement,
};

type Observation<T> = Result<T, Box<dyn Error>>;
type Helpers<'a> = BTreeMap<NameId, &'a TypedFunctionDef>;

fn type_fact(ty: &Type) -> Observation<Value> {
    Ok(match ty {
        Type::Unit => json!("unit"),
        Type::Bool => json!("bool"),
        Type::Int(width) => json!(format!("{width:?}").to_ascii_lowercase()),
        Type::Enum(layout) => json!({"enum": layout.name.as_str()}),
        _ => {
            return Err(format!(
                "unsupported checked enum-input type: {}",
                ty.compact_display()
            )
            .into());
        }
    })
}

fn layout_fact(layout: &EnumType) -> Observation<Value> {
    let variants = layout.variants.iter().enumerate().map(|(index, variant)| {
        let payload = match &variant.kind {
            EnumVariantKind::Unit => json!({"kind": "unit"}),
            EnumVariantKind::Tuple(types) => json!({
                "kind": "tuple", "members": types.iter().map(type_fact).collect::<Observation<Vec<_>>>()?,
            }),
            EnumVariantKind::Struct(_) => return Err("record variants outside enum input cohort".into()),
        };
        Ok(json!({"index": index, "name": variant.name.as_str(), "payload": payload}))
    }).collect::<Observation<Vec<_>>>()?;
    Ok(json!({"name": layout.name.as_str(), "variants": variants}))
}

fn callee(expr: &TypedExpr) -> Observation<&FunctionType> {
    match &expr.ty {
        Type::Function(function) => Ok(function),
        _ => Err("checked call target has no function type".into()),
    }
}

fn constructor(expr: &TypedExpr) -> Observation<Value> {
    let TypedExprKind::Call {
        callee: target,
        args,
    } = &expr.kind
    else {
        return Err("expected a checked variant constructor call".into());
    };
    let Some(StaticFunction::Constructor { variant }) = callee(&target.node)?.callee.as_ref()
    else {
        return Err("constructor has no resolved variant ordinal".into());
    };
    let Type::Enum(layout) = &expr.ty else {
        return Err("constructor result is not an enum".into());
    };
    let declared_variant = layout
        .variants
        .get(*variant)
        .ok_or("invalid variant ordinal")?;
    let EnumVariantKind::Tuple(members) = &declared_variant.kind else {
        return Err("expected a positional constructor payload".into());
    };
    if args.len() != members.len() {
        return Err("checked constructor arity differs from its payload".into());
    }

    let payload = args
        .iter()
        .zip(members)
        .map(|(arg, expected)| {
            let ty = type_fact(&arg.node.ty)?;
            if ty != type_fact(expected)? {
                return Err("checked constructor argument type differs from its payload".into());
            }
            let value = match &arg.node.kind {
                TypedExprKind::Literal(Literal::Boolean(value)) => json!(value),
                TypedExprKind::Literal(Literal::Integer(value)) => {
                    json!(value.value().ok_or("invalid checked integer")?.to_string())
                }
                _ => return Err("expected a scalar checked constructor argument".into()),
            };
            Ok(json!({"type": ty, "value": value}))
        })
        .collect::<Observation<Vec<_>>>()?;
    Ok(json!({
        "enum": layout.name.as_str(), "variant": declared_variant.name.as_str(),
        "index": variant, "payload": payload,
    }))
}

fn call(expr: &TypedExpr, helpers: &Helpers<'_>) -> Observation<Value> {
    let TypedExprKind::Call {
        callee: target,
        args,
    } = &expr.kind
    else {
        return Err("expected a checked helper call".into());
    };
    let Some(StaticFunction::Named(id)) = callee(&target.node)?.callee.as_ref() else {
        return Err("helper call has no resolved declaration identity".into());
    };
    let helper = helpers
        .get(id)
        .ok_or("resolved call target is not a local helper")?;
    Ok(json!({
        "target": helper.name.as_str(),
        "arguments": args.iter().map(|arg| constructor(&arg.node)).collect::<Observation<Vec<_>>>()?,
        "result": type_fact(&expr.ty)?,
    }))
}

fn calls(body: &TypedBlock, helpers: &Helpers<'_>) -> Observation<Vec<Value>> {
    let mut calls = Vec::new();
    for statement in &body.statements {
        let TypedStatement::Expression(expr) = statement else {
            return Err("expected a checked expression in each enum-input script".into());
        };
        calls.push(call(&expr.node, helpers)?);
    }
    if let Some(tail) = &body.tail_expression {
        calls.push(call(&tail.node, helpers)?);
    }
    Ok(calls)
}

fn observe(source: &str) -> Observation<Value> {
    let parsed = parse_program(source);
    if !parsed.errors().is_empty() {
        return Err(format!("native parsing failed: {:?}", parsed.errors()).into());
    }
    let checked = typecheck_program(
        parsed.program().ok_or("missing parsed program")?,
        TypecheckOptions::default(),
    )
    .map_err(|failure| format!("native type checking failed: {:?}", failure.errors))?;
    let mut declarations = Vec::new();
    let mut helpers = BTreeMap::new();
    let mut signatures = Vec::new();
    let mut scripts = Vec::new();
    for item in &checked.program.definitions {
        match item {
            TypedDefinition::Enum(def) => declarations.push(layout_fact(&def.ty)?),
            TypedDefinition::Function(fun) if fun.export.is_none() => {
                helpers.insert(fun.id, fun);
                let parameters = fun
                    .ty
                    .params
                    .iter()
                    .map(|param| {
                        Ok(json!({"name": param.name.as_str(), "type": type_fact(&param.ty)?}))
                    })
                    .collect::<Observation<Vec<_>>>()?;
                signatures.push(json!({
                    "name": fun.name.as_str(), "parameters": parameters, "result": type_fact(&fun.ty.result)?,
                }));
            }
            TypedDefinition::Function(fun) if fun.export == Some(FunctionExport::Script) => {
                scripts.push(fun)
            }
            _ => return Err("unexpected checked definition in the enum fixture cohort".into()),
        }
    }
    let calls = scripts
        .into_iter()
        .map(|script| {
            Ok(json!({"name": script.name.as_str(), "calls": calls(&script.body, &helpers)?}))
        })
        .collect::<Observation<Vec<_>>>()?;
    Ok(json!({"declarations": declarations, "helpers": signatures, "scripts": calls}))
}

fn main() -> Observation<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    println!("{}", observe(&source)?);
    Ok(())
}
