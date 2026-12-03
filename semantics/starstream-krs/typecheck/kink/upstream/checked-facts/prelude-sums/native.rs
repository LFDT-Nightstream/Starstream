//! Project prelude sum constructors, calls and patterns from the pinned checked AST.
use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_types::{
    EnumType, EnumVariantKind, FunctionExport, Literal, NameId, Spanned, StaticFunction, Type,
    TypedBlock, TypedDefinition, TypedExpr, TypedExprKind, TypedPattern, TypedStatement,
};

type Observation<T> = Result<T, Box<dyn Error>>;
type Helpers<'a> = BTreeMap<NameId, &'a str>;
type Bindings<'a> = BTreeMap<&'a str, (&'static str, usize)>;

fn enum_layout(ty: &Type) -> Observation<&EnumType> {
    match ty {
        Type::Enum(layout) if matches!(layout.name.as_str(), "Option" | "Result") => Ok(layout),
        _ => Err(format!("expected a prelude sum, found {}", ty.compact_display()).into()),
    }
}

fn payload_types(kind: &EnumVariantKind) -> Observation<&[Type]> {
    match kind {
        EnumVariantKind::Unit => Ok(&[]),
        EnumVariantKind::Tuple(types) => Ok(types),
        EnumVariantKind::Struct(_) => Err("unexpected record payload in prelude sum".into()),
    }
}

fn type_fact(ty: &Type) -> Observation<Value> {
    Ok(match ty {
        Type::Unit => json!("unit"),
        Type::Bool => json!("bool"),
        Type::Int(width) => json!(format!("{width:?}").to_ascii_lowercase()),
        Type::Record(record) => json!({
            "record": record.fields.iter().map(|field| {
                Ok(json!([field.name.as_str(), type_fact(&field.ty)?]))
            }).collect::<Observation<Vec<_>>>()?,
        }),
        Type::Enum(_) => {
            let layout = enum_layout(ty)?;
            let cases = layout
                .variants
                .iter()
                .map(|variant| {
                    let fields = payload_types(&variant.kind)?
                        .iter()
                        .map(type_fact)
                        .collect::<Observation<Vec<_>>>()?;
                    Ok(json!([variant.name.as_str(), fields]))
                })
                .collect::<Observation<Vec<_>>>()?;
            json!({ "sum": layout.name.as_str(), "cases": cases })
        }
        _ => return Err(format!("unsupported checked sum type: {}", ty.compact_display()).into()),
    })
}

fn variant(ty: &Type, index: usize, fields: Vec<Value>) -> Observation<Value> {
    let layout = enum_layout(ty)?;
    let declared = layout
        .variants
        .get(index)
        .ok_or("invalid checked sum discriminant")?;
    if payload_types(&declared.kind)?.len() != fields.len() {
        return Err("checked constructor payload arity mismatch".into());
    }
    Ok(json!({ "kind": "variant", "index": index, "type": type_fact(ty)?, "fields": fields }))
}

fn expression(
    expr: &TypedExpr,
    bindings: &Bindings<'_>,
    helpers: &Helpers<'_>,
) -> Observation<Value> {
    Ok(match &expr.kind {
        TypedExprKind::Grouping(inner) => expression(&inner.node, bindings, helpers)?,
        TypedExprKind::Literal(Literal::Unit) => json!({ "kind": "unit", "type": "unit" }),
        TypedExprKind::Literal(Literal::Integer(integer)) => json!({
            "kind": "integer", "type": type_fact(&expr.ty)?, "value": integer.value().ok_or("invalid integer")?.to_string(),
        }),
        TypedExprKind::Literal(Literal::Boolean(value)) => {
            json!({ "kind": "boolean", "type": "bool", "value": value })
        }
        TypedExprKind::ScopedName {
            constant: Some(index),
            ..
        } => variant(&expr.ty, *index, Vec::new())?,
        TypedExprKind::ScopedName {
            name,
            constant: None,
        } if name.len() == 1 => {
            let (kind, index) = bindings
                .get(name[0].as_str())
                .ok_or("unbound checked lexical reference")?;
            json!({ "kind": kind, "index": index, "type": type_fact(&expr.ty)? })
        }
        TypedExprKind::Call { callee, args } => {
            let Type::Function(signature) = &callee.node.ty else {
                return Err("checked callee has no function type".into());
            };
            let arguments = args
                .iter()
                .map(|arg| expression(&arg.node, bindings, helpers))
                .collect::<Observation<Vec<_>>>()?;
            match &signature.callee {
                Some(StaticFunction::Constructor { variant: index }) => {
                    variant(&expr.ty, *index, arguments)?
                }
                Some(StaticFunction::Named(id)) => {
                    let target = helpers
                        .get(id)
                        .ok_or("resolved callee is not a local helper")?;
                    json!({ "kind": "call", "target": target, "type": type_fact(&expr.ty)?, "arguments": arguments })
                }
                _ => return Err("unresolved checked call target".into()),
            }
        }
        _ => return Err(format!("unsupported prelude sum expression: {:?}", expr.kind).into()),
    })
}

fn matched<'a>(
    subject: &TypedExpr,
    pattern: &'a TypedPattern,
    bindings: &Bindings<'a>,
) -> Observation<(usize, Vec<Value>, Bindings<'a>)> {
    let layout = enum_layout(&subject.ty)?;
    let (index, patterns) = match pattern {
        TypedPattern::Tuple { name, fields } => {
            let name = name.last().ok_or("empty checked tuple pattern name")?;
            let index = layout
                .variants
                .iter()
                .position(|variant| variant.name.as_str() == name.as_str())
                .ok_or("tuple pattern belongs to a different checked sum")?;
            (index, fields.as_slice())
        }
        TypedPattern::Constant { variant, .. } => (*variant, &[][..]),
        _ => return Err("expected a checked prelude variant pattern".into()),
    };
    let variant = layout
        .variants
        .get(index)
        .ok_or("invalid checked pattern discriminant")?;
    let types = payload_types(&variant.kind)?;
    if patterns.len() != types.len() {
        return Err("checked pattern payload arity mismatch".into());
    }
    let mut branch_scope = bindings.clone();
    let fields = patterns
        .iter()
        .zip(types)
        .enumerate()
        .map(|(field, (pattern, ty))| {
            let TypedPattern::Binding(name) = pattern else {
                return Err("expected a checked payload binding".into());
            };
            branch_scope.insert(name.as_str(), ("payload", field));
            Ok(json!({ "field": field, "type": type_fact(ty)? }))
        })
        .collect::<Observation<Vec<_>>>()?;
    Ok((index, fields, branch_scope))
}

fn block<'a>(
    statements: &'a [TypedStatement],
    tail: Option<&'a Spanned<TypedExpr>>,
    bindings: &Bindings<'a>,
    helpers: &Helpers<'_>,
) -> Observation<Value> {
    Ok(match statements.split_first() {
        Some((TypedStatement::Expression(value), rest)) => json!({
            "discard": expression(&value.node, bindings, helpers)?, "next": block(rest, tail, bindings, helpers)?,
        }),
        Some((TypedStatement::Return(Some(value)), [])) => {
            json!({ "return": expression(&value.node, bindings, helpers)? })
        }
        Some((
            TypedStatement::VariableDeclaration {
                pattern,
                value,
                else_branch: Some(fallback),
                ..
            },
            rest,
        )) => {
            let (index, fields, success) = matched(&value.node, pattern, bindings)?;
            json!({ "match": expression(&value.node, bindings, helpers)?, "arms": [
                json!({ "index": index, "fields": fields, "body": block(rest, tail, &success, helpers)? }),
                json!({ "default": block_fact(fallback, bindings, helpers)? }),
            ] })
        }
        None => match tail.map(|tail| &tail.node) {
            Some(TypedExpr {
                kind: TypedExprKind::Match { scrutinee, arms },
                ..
            }) => {
                let branches = arms.iter().map(|arm| {
                    let (index, fields, scope) = matched(&scrutinee.node, &arm.pattern, bindings)?;
                    Ok(json!({ "index": index, "fields": fields, "body": block_fact(&arm.body, &scope, helpers)? }))
                }).collect::<Observation<Vec<_>>>()?;
                json!({ "match": expression(&scrutinee.node, bindings, helpers)?, "arms": branches })
            }
            Some(expr) => json!({ "tail": expression(expr, bindings, helpers)? }),
            None => json!({ "tail": { "kind": "unit", "type": "unit" } }),
        },
        _ => return Err("unsupported checked prelude sum statement".into()),
    })
}

fn block_fact<'a>(
    body: &'a TypedBlock,
    scope: &Bindings<'a>,
    helpers: &Helpers<'_>,
) -> Observation<Value> {
    block(
        &body.statements,
        body.tail_expression.as_ref(),
        scope,
        helpers,
    )
}

fn observe(source: &str) -> Observation<Vec<Value>> {
    let parsed = parse_program(source);
    if !parsed.errors().is_empty() {
        return Err(format!("native parsing failed: {:?}", parsed.errors()).into());
    }
    let checked = typecheck_program(
        parsed.program().ok_or("missing parsed program")?,
        TypecheckOptions::default(),
    )
    .map_err(|failure| format!("native type checking failed: {:?}", failure.errors))?;
    if checked
        .program
        .definitions
        .iter()
        .any(|item| matches!(item, TypedDefinition::Enum(_)))
    {
        return Err("these fixtures must use only prelude enums".into());
    }
    let routines = checked
        .program
        .definitions
        .iter()
        .filter_map(|definition| match definition {
            TypedDefinition::Function(routine)
                if routine.export.is_none() || routine.export == Some(FunctionExport::Script) =>
            {
                Some(routine)
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    let helpers = routines
        .iter()
        .filter(|routine| routine.export.is_none())
        .map(|routine| (routine.id, routine.name.as_str()))
        .collect();
    routines.into_iter().map(|routine| {
        let bindings = routine.ty.params.iter().enumerate().map(|(index, param)| (param.name.as_str(), ("parameter", index)))
            .collect();
        let parameters = routine.ty.params.iter().map(|param| Ok(json!([param.name.as_str(), type_fact(&param.ty)?])))
            .collect::<Observation<Vec<_>>>()?;
        Ok(json!({
            "name": routine.name.as_str(), "parameters": parameters, "result": type_fact(&routine.ty.result)?,
            "body": block_fact(&routine.body, &bindings, &helpers)?,
        }))
    }).collect()
}

fn main() -> Observation<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    println!("{}", serde_json::to_string(&observe(&source)?)?);
    Ok(())
}
