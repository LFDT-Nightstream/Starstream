//! Observe checked source facts from the native typechecker artifact.

use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_types::{
    FunctionExport, Literal, NameId, RecordType, StaticFunction, Type, TypedBlock, TypedDefinition,
    TypedExpr, TypedExprKind, TypedFunctionDef, TypedIfCondition, TypedMatchArm, TypedPattern,
    TypedStatement, TypedUtxoDef, TypedUtxoPart, UnaryOp,
};

type Observation<T> = Result<T, Box<dyn Error>>;

#[derive(Clone)]
struct Binding {
    kind: &'static str,
    ty: Value,
}

#[derive(Clone, Copy)]
enum MemberKind {
    Constructor,
    PublicMethod,
}

struct MemberTarget<'a> {
    owner: &'a str,
    owner_id: NameId,
    name: &'a str,
    kind: MemberKind,
}

type ResourceTargets<'a> = BTreeMap<NameId, MemberTarget<'a>>;

#[derive(Clone)]
struct Scope<'a> {
    bindings: BTreeMap<String, Binding>,
    targets: &'a ResourceTargets<'a>,
}

impl<'a> Scope<'a> {
    fn new(targets: &'a ResourceTargets<'a>) -> Self {
        Self {
            bindings: BTreeMap::new(),
            targets,
        }
    }
}

fn record_fields(record: &RecordType) -> Observation<Vec<Value>> {
    record
        .fields
        .iter()
        .map(|field| {
            Ok(json!({
                "name": field.name.as_str(), "type": resolved_type(&field.ty)?,
            }))
        })
        .collect()
}

fn resolved_type(ty: &Type) -> Observation<Value> {
    match ty {
        Type::Unit => Ok(json!("unit")),
        Type::Bool => Ok(json!("bool")),
        Type::Int(width) => Ok(json!(format!("{width:?}").to_ascii_lowercase())),
        Type::Record(record) => Ok(json!({ "record": record_fields(record)? })),
        Type::Utxo(utxo) => Ok(json!({ "utxo": utxo.name })),
        _ => Err(format!("unsupported checked type {}", ty.compact_display()).into()),
    }
}

fn unit() -> Value {
    json!({ "kind": "unit", "type": "unit" })
}

fn literal_fact(expr: &TypedExpr, scope: &Scope) -> Observation<Value> {
    let mut fact = expression(expr, scope)?;
    if let TypedExprKind::Literal(Literal::Integer(integer)) = &expr.kind {
        fact["value"] = json!(
            integer
                .value()
                .ok_or("invalid checked integer")?
                .to_string()
        );
    }
    Ok(fact)
}

fn resource_call(
    target: &MemberTarget,
    result: &Type,
    callee: &TypedExpr,
    arguments: Vec<Value>,
    scope: &Scope,
) -> Observation<Value> {
    let ty = resolved_type(result)?;
    let call_target = json!({ "owner": target.owner, "name": target.name });
    match (target.kind, &callee.kind) {
        (MemberKind::Constructor, TypedExprKind::ScopedName { .. }) => {
            if !matches!(result, Type::Utxo(owner) if owner.id == target.owner_id) {
                return Err("constructor result identifies a different UTXO owner".into());
            }
            Ok(
                json!({ "kind": "construct", "target": call_target, "type": ty, "arguments": arguments }),
            )
        }
        (
            MemberKind::PublicMethod,
            TypedExprKind::FieldAccess {
                target: receiver,
                field,
            },
        ) => {
            if !matches!(&receiver.node.ty, Type::Utxo(owner) if owner.id == target.owner_id)
                || field.as_str() != target.name
            {
                return Err(
                    "public method target identifies a different receiver or member".into(),
                );
            }
            Ok(json!({
                "kind": "public-method", "target": call_target, "type": ty, "arguments": arguments,
                "receiver": expression(&receiver.node, scope)?,
            }))
        }
        _ => Err("expected a constructor or public method invocation".into()),
    }
}

fn expression(expr: &TypedExpr, scope: &Scope) -> Observation<Value> {
    let ty = resolved_type(&expr.ty)?;
    match &expr.kind {
        TypedExprKind::Literal(Literal::Unit) => Ok(unit()),
        TypedExprKind::Literal(Literal::Integer(_)) => Ok(json!({ "kind": "integer", "type": ty })),
        TypedExprKind::Literal(Literal::Boolean(value)) => {
            Ok(json!({ "kind": "boolean", "type": ty, "value": value }))
        }
        TypedExprKind::Grouping(inner) => expression(&inner.node, scope),
        TypedExprKind::StructConstructor { fields, .. } => {
            let Type::Record(record) = &expr.ty else {
                return Err("expected a checked record constructor".into());
            };
            if fields.len() != record.fields.len() {
                return Err("checked record initializer has the wrong width".into());
            }
            let fields = record
                .fields
                .iter()
                .map(|field| {
                    let name = field.name.as_str();
                    let value = &fields
                        .iter()
                        .find(|initializer| initializer.name.as_str() == name)
                        .ok_or("checked record initializer omitted a field")?
                        .value
                        .node;
                    Ok(json!({ "name": name, "value": literal_fact(value, scope)? }))
                })
                .collect::<Observation<Vec<_>>>()?;
            Ok(json!({ "kind": "record", "type": ty, "fields": fields }))
        }
        TypedExprKind::FieldAccess { target, field } => {
            let Type::Record(record) = &target.node.ty else {
                return Err("expected a checked record receiver".into());
            };
            let name = field.as_str();
            let index = record
                .fields
                .iter()
                .position(|field| field.name.as_str() == name)
                .ok_or("checked record field is absent from its receiver")?;
            Ok(json!({
                "kind": "field", "type": ty, "receiver": expression(&target.node, scope)?,
                "name": name, "index": index,
            }))
        }
        TypedExprKind::If { .. } => {
            let mut facts = branch(expr, scope)?;
            facts["type"] = ty;
            Ok(facts)
        }
        TypedExprKind::Match { scrutinee, arms } => scalar_match(&scrutinee.node, arms, ty, scope),
        TypedExprKind::Disclose { expr } => Ok(json!({
            "kind": "disclose", "type": ty, "value": expression(&expr.node, scope)?,
        })),
        // The checked KRS artifact stores a signed literal directly.
        TypedExprKind::Unary {
            op: UnaryOp::Negate,
            expr,
        } if matches!(expr.node.kind, TypedExprKind::Literal(Literal::Integer(_))) => {
            Ok(json!({ "kind": "integer", "type": ty }))
        }
        TypedExprKind::ScopedName {
            name,
            constant: None,
        } if name.len() == 1 => {
            let name = name[0].as_str();
            let binding = scope
                .bindings
                .get(name)
                .ok_or("expected a resolved lexical reference")?;
            Ok(json!({ "kind": binding.kind, "name": name, "type": ty }))
        }
        TypedExprKind::Binary { op, left, right } => Ok(json!({
            "kind": "binary", "type": ty, "operator": op.as_str(), "operandType": resolved_type(&left.node.ty)?,
            "left": expression(&left.node, scope)?, "right": expression(&right.node, scope)?,
        })),
        TypedExprKind::Call { callee, args } => {
            if let Type::Function(signature) = &callee.node.ty
                && let Some(StaticFunction::Named(id)) = signature.callee
                && let Some(target) = scope.targets.get(&id)
            {
                let arguments = args
                    .iter()
                    .map(|arg| literal_fact(&arg.node, scope))
                    .collect::<Observation<Vec<_>>>()?;
                return resource_call(target, &expr.ty, &callee.node, arguments, scope);
            }
            let TypedExprKind::ScopedName {
                name,
                constant: None,
            } = &callee.node.kind
            else {
                return Err("expected a resolved helper callee".into());
            };
            let [name] = name.as_slice() else {
                return Err("expected a same-module helper callee".into());
            };
            let arguments = args
                .iter()
                .map(|argument| expression(&argument.node, scope))
                .collect::<Observation<Vec<_>>>()?;
            Ok(json!({ "kind": "call", "name": name.as_str(), "type": ty, "arguments": arguments }))
        }
        _ => Err(format!("unsupported checked expression {:?}", expr.kind).into()),
    }
}

fn scalar_match(
    subject: &TypedExpr,
    arms: &[TypedMatchArm],
    ty: Value,
    scope: &Scope,
) -> Observation<Value> {
    let (last, preceding) = arms.split_last().ok_or("checked match has no arms")?;
    match (&subject.ty, &last.pattern, preceding) {
        (_, TypedPattern::Wildcard, _) => {}
        (Type::Bool, TypedPattern::Literal(Literal::Boolean(last)), [first]) if matches!(&first.pattern, TypedPattern::Literal(Literal::Boolean(first)) if first != last) =>
            {}
        _ => return Err("expected a wildcard or the sole remaining Boolean literal".into()),
    }
    let subject = expression(subject, scope)?;
    let branches = preceding
        .iter()
        .map(|arm| {
            let pattern = match &arm.pattern {
                TypedPattern::Literal(Literal::Boolean(value)) => json!({
                    "kind": "boolean", "type": "bool", "value": value,
                }),
                TypedPattern::Literal(Literal::Integer(value)) => json!({
                    "kind": "integer", "type": subject["type"],
                    "value": value.value().ok_or("invalid checked match literal")?.to_string(),
                }),
                _ => return Err("expected a scalar literal match arm".into()),
            };
            Ok(json!({ "pattern": pattern, "body": block(&arm.body, scope)? }))
        })
        .collect::<Observation<Vec<_>>>()?;
    Ok(json!({
        "kind": "match", "type": ty, "subject": subject, "arms": branches,
        "fallback": block(&last.body, scope)?,
    }))
}

fn branch(expr: &TypedExpr, scope: &Scope) -> Observation<Value> {
    let TypedExprKind::If {
        branches,
        else_branch,
    } = &expr.kind
    else {
        return Err("expected a checked conditional".into());
    };
    let [(TypedIfCondition::Bool(condition), yes), rest @ ..] = branches.as_slice() else {
        return Err("expected a Boolean branch".into());
    };
    let mut no = match else_branch {
        Some(no) => block(no, scope)?,
        None => json!({ "statements": [], "result": unit() }),
    };
    for (condition, yes) in rest.iter().rev() {
        let TypedIfCondition::Bool(condition) = condition else {
            return Err("expected Boolean else-if condition".into());
        };
        let mut nested = json!({
            "kind": "if", "condition": expression(&condition.node, scope)?,
            "yes": block(yes, scope)?, "no": no,
        });
        no = if expr.ty == Type::Unit {
            json!({ "statements": [nested], "result": unit() })
        } else {
            nested["type"] = resolved_type(&expr.ty)?;
            json!({ "statements": [], "result": nested })
        };
    }
    Ok(json!({
        "kind": "if", "condition": expression(&condition.node, scope)?,
        "yes": block(yes, scope)?, "no": no,
    }))
}

fn block(body: &TypedBlock, outer: &Scope) -> Observation<Value> {
    let mut scope = outer.clone();
    let mut statements = Vec::new();
    for statement in &body.statements {
        match statement {
            TypedStatement::VariableDeclaration {
                mutable,
                pattern: TypedPattern::Binding(name),
                value,
                else_branch: None,
                ..
            } => {
                let name = name.as_str();
                let ty = resolved_type(&value.node.ty)?;
                statements.push(json!({
                    "kind": "bind", "name": name, "type": ty, "mutable": mutable,
                    "value": expression(&value.node, &scope)?,
                }));
                scope
                    .bindings
                    .insert(name.to_owned(), Binding { kind: "local", ty });
            }
            TypedStatement::Assignment { target, value } => {
                let name = target.as_str();
                let binding = scope
                    .bindings
                    .get(name)
                    .ok_or("expected a resolved assignment target")?;
                let kind = if binding.kind == "storage" {
                    "storage-write"
                } else {
                    "assign"
                };
                statements.push(json!({
                    "kind": kind, "name": name, "type": binding.ty,
                    "value": expression(&value.node, &scope)?,
                }));
            }
            TypedStatement::Expression(expr) => {
                if let TypedExprKind::Yield { abis } = &expr.node.kind {
                    let abis: Vec<_> = abis.iter().map(|abi| abi.name.as_str()).collect();
                    statements.push(json!({ "kind": "yield", "abis": abis }));
                } else {
                    if expr.node.ty != Type::Unit {
                        return Err("expected a unit-valued conditional statement".into());
                    }
                    statements.push(branch(&expr.node, &scope)?);
                }
            }
            TypedStatement::While { condition, body } => {
                statements.push(json!({
                    "kind": "while", "condition": expression(&condition.node, &scope)?,
                    "body": block(body, &scope)?,
                }));
            }
            TypedStatement::Return(value) => {
                let value = match value {
                    Some(value) => expression(&value.node, &scope)?,
                    None => unit(),
                };
                statements.push(json!({ "kind": "return", "value": value }));
                return Ok(json!({ "statements": statements, "result": unit() }));
            }
            _ => return Err("statement is outside the checked facts projection".into()),
        }
    }
    let result = match &body.tail_expression {
        Some(tail)
            if tail.node.ty == Type::Unit && matches!(tail.node.kind, TypedExprKind::If { .. }) =>
        {
            statements.push(branch(&tail.node, &scope)?);
            unit()
        }
        Some(tail) => expression(&tail.node, &scope)?,
        None => unit(),
    };
    Ok(json!({ "statements": statements, "result": result }))
}

fn routine(function: &TypedFunctionDef, outer: &Scope) -> Observation<(Vec<Value>, Value)> {
    let mut scope = outer.clone();
    let mut parameters = Vec::new();
    for parameter in &function.ty.params {
        let name = parameter.name.as_str();
        let ty = resolved_type(&parameter.ty)?;
        parameters.push(json!({ "name": name, "type": ty }));
        scope.bindings.insert(
            name.to_owned(),
            Binding {
                kind: "parameter",
                ty,
            },
        );
    }
    Ok((parameters, block(&function.body, &scope)?))
}

fn function(function: &TypedFunctionDef, scope: &Scope) -> Observation<Value> {
    let (parameters, body) = routine(function, scope)?;
    let mut facts = json!({
        "name": function.name.as_str(),
        "parameters": parameters,
        "result": resolved_type(&function.ty.result)?,
        "body": body,
    });
    if function.export == Some(FunctionExport::Script) {
        facts["kind"] = json!("script");
    }
    Ok(facts)
}

fn storage_facts(utxo: &TypedUtxoDef, targets: &ResourceTargets) -> Observation<Value> {
    let mut scope = Scope::new(targets);
    let mut fields = Vec::new();
    for part in &utxo.parts {
        if let TypedUtxoPart::Storage(globals) = part {
            for field in globals {
                let name = field.name.as_str();
                let ty = resolved_type(&field.ty)?;
                fields.push(json!({ "name": name, "type": ty }));
                scope.bindings.insert(
                    name.to_owned(),
                    Binding {
                        kind: "storage",
                        ty,
                    },
                );
            }
        }
    }
    let mut constructors = Vec::new();
    let mut public_methods = Vec::new();
    for part in &utxo.parts {
        match part {
            TypedUtxoPart::Storage(_) => {}
            TypedUtxoPart::Function(member) if member.export == Some(FunctionExport::UtxoMain) => {
                let (parameters, body) = routine(member, &scope)?;
                constructors.push(
                    json!({ "name": member.name.as_str(), "parameters": parameters, "body": body }),
                );
            }
            TypedUtxoPart::Function(member)
                if member.export == Some(FunctionExport::UtxoPublic) =>
            {
                public_methods.push(function(member, &scope)?);
            }
            _ => return Err("expected a checked UTXO constructor or public method".into()),
        }
    }
    let mut facts = json!({ "kind": "utxo", "name": utxo.name.as_str(), "fields": fields, "constructors": constructors });
    if !public_methods.is_empty() {
        facts["publicMethods"] = json!(public_methods);
    }
    Ok(facts)
}

fn resource_targets(definitions: &[TypedDefinition]) -> ResourceTargets<'_> {
    let mut targets = BTreeMap::new();
    for definition in definitions {
        let TypedDefinition::Utxo(utxo) = definition else {
            continue;
        };
        for part in &utxo.parts {
            let TypedUtxoPart::Function(member) = part else {
                continue;
            };
            let kind = match member.export {
                Some(FunctionExport::UtxoMain) => MemberKind::Constructor,
                Some(FunctionExport::UtxoPublic) => MemberKind::PublicMethod,
                _ => continue,
            };
            targets.insert(
                member.id,
                MemberTarget {
                    owner: utxo.name.as_str(),
                    owner_id: utxo.ty.id,
                    name: member.name.as_str(),
                    kind,
                },
            );
        }
    }
    targets
}

fn main() -> Observation<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let (parsed, errors) = parse_program(&source).into_output_errors();
    if !errors.is_empty() {
        return Err(format!("native parse failed: {errors:?}").into());
    }
    let checked = typecheck_program(
        &parsed.ok_or("expected parsed source")?,
        TypecheckOptions::default(),
    )
    .map_err(|errors| format!("native check failed: {errors:?}"))?;
    let definitions = &checked.program.definitions;
    let targets = resource_targets(definitions);
    let outer = Scope::new(&targets);
    let facts = definitions
        .iter()
        .map(|definition| match definition {
            TypedDefinition::Function(helper) if helper.export.is_none() || helper.export == Some(FunctionExport::Script) => function(helper, &outer),
            TypedDefinition::Struct(record) => Ok(json!({
                "kind": "record", "name": record.ty.name.as_str(), "fields": record_fields(&record.ty)?,
            })),
            TypedDefinition::Utxo(utxo) => storage_facts(utxo, &targets),
            _ => Err("expected a checked helper or UTXO".into()),
        })
        .collect::<Observation<Vec<_>>>()?;
    if facts.is_empty() {
        return Err("expected a checked helper or UTXO".into());
    }
    serde_json::to_writer(io::stdout().lock(), &facts)?;
    Ok(())
}
