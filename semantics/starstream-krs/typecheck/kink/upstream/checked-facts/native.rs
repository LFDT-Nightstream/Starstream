//! Observe checked source facts from the native typechecker artifact.

use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, Read};
use std::path::Path;

use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, TypecheckOptions, TypedModuleGraph, parse_program, typecheck_modules, typecheck_program};
use starstream_compiler::typecheck::TypedModuleContents;
use starstream_types::{
    AbiType, BinaryOp, EnumType, EnumVariantKind, FunctionExport, FunctionKind, FunctionType, ImportSource,
    Literal, NameId, RecordFieldType, RecordType, StaticFunction, Type, TypedBlock,
    TypedAbiMethodDecl, TypedDefinition, TypedEffectHandler, TypedExpr, TypedExprKind, TypedFunctionDef, TypedFunctionParam, TypedIfCondition,
    TypedMatchArm, TypedPattern, TypedStatement, TypedTestDef, TypedTokenDef, TypedTokenPart, TypedUtxoDef,
    TypedUtxoPart, UnaryOp, FileSystem,
};

type Observation<T> = Result<T, Box<dyn Error>>;

#[derive(Clone)]
struct Binding {
    kind: &'static str,
    ty: Value,
}

#[derive(Clone)]
struct PatternPlace {
    depth: usize,
    path: Vec<usize>,
}

#[derive(Clone, Copy)]
enum MemberKind {
    Constructor,
    PublicMethod,
    TokenMint,
    TokenBurn,
}

struct MemberTarget<'a> {
    owner: &'a str,
    owner_id: NameId,
    name: &'a str,
    kind: MemberKind,
}

type ResourceTargets<'a> = BTreeMap<NameId, MemberTarget<'a>>;
type AbiDeclarations<'a> = BTreeMap<&'a str, &'a AbiType>;

#[derive(Default)]
struct ResourceDetails<'a> {
    events: BTreeMap<NameId, Value>,
    effects: BTreeMap<NameId, Value>,
    routines: BTreeMap<NameId, &'a str>,
    imports: BTreeMap<NameId, Value>,
    private_methods: BTreeMap<NameId, Value>,
}

struct WorkspaceTarget<'a> {
    module: &'a str,
    kind: &'static str,
}

type WorkspaceTargets<'a> = BTreeMap<NameId, WorkspaceTarget<'a>>;

#[derive(Clone)]
struct Scope<'a> {
    bindings: BTreeMap<String, Binding>,
    targets: &'a ResourceTargets<'a>,
    abis: &'a AbiDeclarations<'a>,
    exact_integer_tails: bool,
    resource_details: Option<&'a ResourceDetails<'a>>,
    whole_body: bool,
    workspace_targets: Option<&'a WorkspaceTargets<'a>>,
    pattern_depth: usize,
    pattern_places: BTreeMap<String, PatternPlace>,
}

impl<'a> Scope<'a> {
    fn new(targets: &'a ResourceTargets<'a>, abis: &'a AbiDeclarations<'a>) -> Self {
        Self {
            bindings: BTreeMap::new(),
            targets,
            abis,
            exact_integer_tails: false,
            resource_details: None,
            whole_body: false,
            workspace_targets: None,
            pattern_depth: 0,
            pattern_places: BTreeMap::new(),
        }
    }
}

fn local_abi<'a>(abi: &'a AbiType, scope: &Scope<'_>) -> Observation<&'a str> {
    let name = abi.name.as_str();
    if scope.abis.get(name).copied() != Some(abi) {
        return Err(format!("expected local ABI {name}").into());
    }
    Ok(name)
}

fn record_fields(record: &RecordType) -> Observation<Vec<Value>> {
    checked_fields(&record.fields)
}

fn checked_fields(fields: &[RecordFieldType]) -> Observation<Vec<Value>> {
    fields
        .iter()
        .map(|field| {
            Ok(json!({
                "name": field.name.as_str(), "type": resolved_type(&field.ty)?,
            }))
        })
        .collect()
}

fn enum_variants(ty: &EnumType) -> Observation<Vec<Value>> {
    ty.variants.iter().map(|variant| {
        let payload = match &variant.kind {
            EnumVariantKind::Unit => json!("unit"),
            EnumVariantKind::Tuple(types) => json!({
                "tuple": types.iter().map(resolved_type).collect::<Observation<Vec<_>>>()?,
            }),
            EnumVariantKind::Struct(fields) => json!({ "record": checked_fields(fields)? }),
        };
        Ok(json!({ "name": variant.name.as_str(), "payload": payload }))
    }).collect()
}

fn resolved_type(ty: &Type) -> Observation<Value> {
    match ty {
        Type::Unit => Ok(json!("unit")),
        Type::Bool => Ok(json!("bool")),
        Type::Int(width) => Ok(json!(format!("{width:?}").to_ascii_lowercase())),
        Type::Record(record) => Ok(json!({ "record": record_fields(record)? })),
        Type::Tuple(members) => Ok(json!({ "tuple": members.iter().map(resolved_type).collect::<Observation<Vec<_>>>()? })),
        Type::Enum(ty) => Ok(json!({ "enum": enum_variants(ty)? })),
        Type::UtxoAny => Ok(json!("utxo")),
        Type::Utxo(utxo) => Ok(json!({ "utxo": utxo.name })),
        Type::TokenAny => Ok(json!("token")),
        Type::Abi(abi) if abi == &Type::token() => Ok(json!("token")),
        Type::Abi(abi) => Ok(json!({ "abi": abi.name.as_str() })),
        Type::Token(token) => Ok(json!({ "token": token.name })),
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
        (MemberKind::TokenMint, TypedExprKind::ScopedName { .. }) => {
            if !matches!(result, Type::Token(owner) if owner.id == target.owner_id) {
                return Err("mint result identifies a different token owner".into());
            }
            Ok(json!({ "kind": "token-mint", "target": call_target, "type": ty, "arguments": arguments }))
        }
        (MemberKind::TokenBurn, TypedExprKind::FieldAccess { target: receiver, field }) => {
            if !matches!(&receiver.node.ty, Type::Token(owner) if owner.id == target.owner_id)
                || field.as_str() != target.name
            {
                return Err("burn target identifies a different token or member".into());
            }
            Ok(json!({
                "kind": "token-burn", "target": call_target, "type": ty, "arguments": arguments,
                "receiver": expression(&receiver.node, scope)?,
            }))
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
        _ => Err("expected a constructor or a method invocation on the declared resource".into()),
    }
}

fn expression(expr: &TypedExpr, scope: &Scope) -> Observation<Value> {
    let ty = resolved_type(&expr.ty)?;
    match &expr.kind {
        TypedExprKind::Literal(Literal::Unit) => Ok(unit()),
        TypedExprKind::Literal(Literal::Integer(integer)) => {
            let mut fact = json!({ "kind": "integer", "type": ty });
            if scope.resource_details.is_some() {
                fact["value"] = json!(integer.value().ok_or("invalid checked integer")?.to_string());
            }
            Ok(fact)
        }
        TypedExprKind::Literal(Literal::Boolean(value)) => {
            Ok(json!({ "kind": "boolean", "type": ty, "value": value }))
        }
        TypedExprKind::Grouping(inner) => expression(&inner.node, scope),
        TypedExprKind::Tuple(members) => Ok(json!({ "kind": "tuple", "type": ty,
            "members": members.iter().map(|member| literal_fact(&member.node, scope)).collect::<Observation<Vec<_>>>()?,
        })),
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
        TypedExprKind::Match { scrutinee, arms } if scope.whole_body => whole_match(&scrutinee.node, arms, ty, scope),
        TypedExprKind::Match { scrutinee, arms } => scalar_match(&scrutinee.node, arms, ty, scope),
        TypedExprKind::Disclose { expr } => Ok(json!({
            "kind": "disclose", "type": ty, "value": expression(&expr.node, scope)?,
        })),
        TypedExprKind::Upcast { expr } if scope.resource_details.is_some() => Ok(json!({
            "kind": "upcast", "type": ty, "value": expression(&expr.node, scope)?,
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
            constant: Some(index),
        } if scope.whole_body && matches!(expr.ty, Type::Enum(_)) => {
            let (tag, kind) = variant_pattern(&expr.ty, name.last().ok_or("unnamed variant")?.as_str())?;
            if tag != *index || !matches!(kind, EnumVariantKind::Unit) {
                return Err("checked constant does not identify a unit variant".into());
            }
            Ok(json!({ "kind": "variant", "type": ty, "index": tag, "fields": [] }))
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
            if let Some(place) = scope.pattern_places.get(name) {
                if ty != binding.ty {
                    return Err("checked pattern reference changes its type".into());
                }
                return Ok(json!({
                    "kind": "pattern-binding", "type": ty, "depth": place.depth, "path": place.path,
                }));
            }
            if let Type::Abi(abi) = &expr.ty
                && scope.resource_details.is_some() && ty != binding.ty
            {
                return Ok(json!({
                    "kind": "narrowed-abi", "type": ty, "abi": local_abi(abi, scope)?,
                    "receiver": { "kind": binding.kind, "name": name, "type": binding.ty },
                }));
            }
            Ok(json!({ "kind": binding.kind, "name": name, "type": ty }))
        }
        TypedExprKind::Binary { op, left, right } => {
            let operand = match op {
                BinaryOp::Less | BinaryOp::Greater | BinaryOp::GreaterEqual | BinaryOp::Equal | BinaryOp::NotEqual => {
                    literal_fact
                }
                _ => expression,
            };
            Ok(json!({
                "kind": "binary", "type": ty, "operator": op.as_str(), "operandType": resolved_type(&left.node.ty)?,
                "left": operand(&left.node, scope)?, "right": operand(&right.node, scope)?,
            }))
        }
        TypedExprKind::Call { callee, args } | TypedExprKind::Emit { callee, args } | TypedExprKind::Raise { callee, args } => {
            if scope.whole_body
                && let Type::Function(signature) = &callee.node.ty
                && let Some(StaticFunction::Constructor { variant }) = signature.callee
            {
                let Type::Enum(enum_type) = &expr.ty else {
                    return Err("expected a checked enum constructor result".into());
                };
                let selected = enum_type.variants.get(variant).ok_or("invalid constructor discriminant")?;
                let EnumVariantKind::Tuple(members) = &selected.kind else {
                    return Err("expected a checked positional variant call".into());
                };
                if !members.iter().eq(args.iter().map(|arg| &arg.node.ty)) {
                    return Err("checked variant argument types differ from its ordered payload".into());
                }
                let fields = args.iter().map(|arg| expression(&arg.node, scope)).collect::<Observation<Vec<_>>>()?;
                return Ok(json!({ "kind": "variant", "type": ty, "index": variant, "fields": fields }));
            }
            if let Some(details) = scope.resource_details
                && let Type::Function(signature) = &callee.node.ty
                && let Some(StaticFunction::Named(id)) = signature.callee
            {
                let arguments = || args.iter().map(|argument| expression(&argument.node, scope))
                    .collect::<Observation<Vec<_>>>();
                if scope.whole_body && signature.kind == FunctionKind::Raise {
                    let effect = resolved_effect(signature, scope)?;
                    let arguments = arguments()?;
                    let types = effect["parameters"].as_array().ok_or("expected checked effect parameters")?;
                    if !types.iter().map(|param| &param["type"]).eq(arguments.iter().map(|arg| &arg["type"]))
                        || effect["result"] != ty
                    {
                        return Err("checked raise differs from its effect signature".into());
                    }
                    return Ok(json!({
                        "kind": "raise", "type": ty, "effect": effect["effect"], "arguments": arguments,
                    }));
                }
                if signature.kind == FunctionKind::Emit {
                    let event = details.events.get(&id).ok_or("expected a local ABI event declaration")?;
                    return Ok(json!({ "kind": "emit", "type": ty, "event": event, "arguments": arguments()? }));
                }
                if let Some(name) = details.routines.get(&id) {
                    let mut fact = json!({ "kind": "call", "name": name, "type": ty, "arguments": arguments()? });
                    if let Some(targets) = scope.workspace_targets {
                        let target = targets.get(&id).ok_or("routine has no owning checked module")?;
                        fact["target"] = json!({ "module": target.module, "kind": target.kind, "name": name });
                    }
                    return Ok(fact);
                }
                if let Some(import) = details.imports.get(&id) {
                    return Ok(json!({ "kind": "import-call", "target": import, "type": ty, "arguments": arguments()? }));
                }
                if let Some(target) = details.private_methods.get(&id) {
                    return Ok(json!({ "kind": "private-call", "target": target, "type": ty, "arguments": arguments()? }));
                }
                if let operation @ (NameId::TOKEN_ATTACH | NameId::TOKEN_DETACH) = id {
                    let TypedExprKind::FieldAccess { target, .. } = &callee.node.kind else {
                        return Err("expected a checked token receiver".into());
                    };
                    return Ok(json!({
                        "kind": "token-operation",
                        "operation": if operation == NameId::TOKEN_ATTACH { "attach" } else { "detach" },
                        "type": ty, "receiver": expression(&target.node, scope)?, "arguments": arguments()?,
                    }));
                }
                if let TypedExprKind::FieldAccess { target, field } = &callee.node.kind {
                    let (owner, abis) = match &target.node.ty {
                        Type::Utxo(utxo) => (Some(utxo.name.as_str()), utxo.possible_abis.as_slice()),
                        Type::Abi(abi) => (None, std::slice::from_ref(abi)),
                        _ => (None, &[][..]),
                    };
                    let matching = abis.iter().filter(|abi| abi.methods.iter()
                        .any(|method| method.id == id && method.name == *field)).collect::<Vec<_>>();
                    if let [abi] = matching.as_slice() {
                        return Ok(json!({
                            "kind": "abi-method", "type": ty,
                            "target": { "abi": local_abi(abi, scope)?, "owner": owner, "name": field.as_str() },
                            "receiver": expression(&target.node, scope)?, "arguments": arguments()?,
                        }));
                    }
                }
            }
            if let Type::Function(signature) = &callee.node.ty
                && let Some(StaticFunction::Named(id)) = signature.callee
                && let Some(target) = scope.targets.get(&id)
            {
                let arguments = args
                    .iter()
                    .map(|arg| literal_fact(&arg.node, scope))
                    .collect::<Observation<Vec<_>>>()?;
                let mut fact = resource_call(target, &expr.ty, &callee.node, arguments, scope)?;
                if let Some(targets) = scope.workspace_targets {
                    let target = targets.get(&id).ok_or("resource member has no owning checked module")?;
                    fact["target"]["module"] = json!(target.module);
                }
                return Ok(fact);
            }
            if scope.workspace_targets.is_some() {
                return Err("expected a call resolved to a checked workspace definition".into());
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

#[derive(Default)]
struct PatternFacts {
    tests: Vec<Value>,
    bindings: Vec<Value>,
}

fn checked_pattern(
    pattern: &TypedPattern, ty: &Type, path: &[usize], facts: &mut PatternFacts, scope: &mut Scope,
) -> Observation<()> {
    match pattern {
        TypedPattern::Wildcard => {}
        TypedPattern::Binding(name) => {
            let name = name.as_str().to_owned();
            let ty = resolved_type(ty)?;
            facts.bindings.push(json!({ "path": path, "type": ty }));
            scope.bindings.insert(name.clone(), Binding { kind: "pattern-binding", ty });
            scope.pattern_places.insert(name, PatternPlace { depth: scope.pattern_depth, path: path.to_vec() });
        }
        TypedPattern::Literal(literal) => {
            let value = match literal {
                Literal::Boolean(value) if ty == &Type::Bool => json!({ "kind": "boolean", "type": "bool", "value": value }),
                Literal::Integer(value) if matches!(ty, Type::Int(_)) => json!({
                    "kind": "integer", "type": resolved_type(ty)?,
                    "value": value.value().ok_or("invalid checked match literal")?.to_string(),
                }),
                _ => return Err("unsupported whole-body checked pattern literal".into()),
            };
            facts.tests.push(json!({ "path": path, "literal": value }));
        }
        TypedPattern::Constant { name, variant } => {
            let (index, kind) = variant_pattern(ty, name.last().ok_or("unnamed variant pattern")?.as_str())?;
            if index != *variant || !matches!(kind, EnumVariantKind::Unit) {
                return Err("checked constant pattern does not identify a unit variant".into());
            }
            facts.tests.push(json!({ "path": path, "variant": index }));
        }
        TypedPattern::AnonTuple { fields } => {
            let Type::Tuple(members) = ty else {
                return Err("expected a checked tuple pattern subject".into());
            };
            positional_patterns(fields, members, path, facts, scope)?;
        }
        TypedPattern::Tuple { name, fields } => {
            let (tag, payload) = variant_pattern(ty, name.last().ok_or("unnamed variant pattern")?.as_str())?;
            let EnumVariantKind::Tuple(members) = payload else {
                return Err("expected a checked positional variant pattern".into());
            };
            facts.tests.push(json!({ "path": path, "variant": tag }));
            positional_patterns(fields, members, path, facts, scope)?;
        }
        TypedPattern::Struct { name, fields } => {
            let members = match ty {
                Type::Record(record) => &record.fields,
                _ => {
                    let (tag, payload) = variant_pattern(ty, name.last().ok_or("unnamed variant pattern")?.as_str())?;
                    let EnumVariantKind::Struct(members) = payload else {
                        return Err("expected a checked record variant pattern".into());
                    };
                    facts.tests.push(json!({ "path": path, "variant": tag }));
                    members
                }
            };
            for field in fields {
                let (index, member) = members.iter().enumerate()
                    .find(|(_, member)| member.name == field.name).ok_or("checked pattern field is absent")?;
                checked_pattern(&field.pattern, &member.ty, &[path, &[index]].concat(), facts, scope)?;
            }
        }
    }
    Ok(())
}

fn variant_pattern<'a>(ty: &'a Type, name: &str) -> Observation<(usize, &'a EnumVariantKind)> {
    let Type::Enum(ty) = ty else {
        return Err("expected a checked enum pattern subject".into());
    };
    ty.variants.iter().enumerate().find(|(_, variant)| variant.name.as_str() == name)
        .map(|(index, variant)| (index, &variant.kind)).ok_or_else(|| "checked enum variant is absent".into())
}

fn positional_patterns(
    fields: &[TypedPattern], members: &[Type], path: &[usize], facts: &mut PatternFacts, scope: &mut Scope,
) -> Observation<()> {
    if fields.len() != members.len() {
        return Err("checked pattern arity differs from its payload".into());
    }
    for (index, (field, ty)) in fields.iter().zip(members).enumerate() {
        checked_pattern(field, ty, &[path, &[index]].concat(), facts, scope)?;
    }
    Ok(())
}

fn whole_match(subject: &TypedExpr, arms: &[TypedMatchArm], ty: Value, scope: &Scope) -> Observation<Value> {
    let mut alternatives = arms.iter().map(|arm| {
        let mut observed = PatternFacts::default();
        let mut scope = scope.clone();
        scope.pattern_depth += 1;
        checked_pattern(&arm.pattern, &subject.ty, &[], &mut observed, &mut scope)?;
        Ok(json!({ "tests": observed.tests, "bindings": observed.bindings, "body": block(&arm.body, &scope)? }))
    }).collect::<Observation<Vec<_>>>()?;
    // A final arm on the sole remaining Boolean value admits every value that reaches it.
    if let [first, second] = alternatives.as_mut_slice() {
        let first = first["tests"].as_array().ok_or("expected checked pattern tests")?;
        let second = second["tests"].as_array_mut().ok_or("expected checked pattern tests")?;
        if let ([left], [right]) = (first.as_slice(), second.as_slice())
            && left["path"] == right["path"]
            && let (Some(left), Some(right)) = (left["literal"]["value"].as_bool(), right["literal"]["value"].as_bool())
            && left != right
        {
            second.clear();
        }
    }
    Ok(json!({ "kind": "match", "type": ty, "subject": expression(subject, scope)?, "arms": alternatives }))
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
    let [(condition, yes), rest @ ..] = branches.as_slice() else {
        return Err("expected a checked branch".into());
    };
    let mut no = match else_branch {
        Some(no) => block(no, scope)?,
        None => json!({ "statements": [], "result": unit() }),
    };
    for (condition, yes) in rest.iter().rev() {
        let mut nested = json!({
            "kind": "if", "condition": condition_fact(condition, scope)?,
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
        "kind": "if", "condition": condition_fact(condition, scope)?,
        "yes": block(yes, scope)?, "no": no,
    }))
}

fn condition_fact(condition: &TypedIfCondition, scope: &Scope) -> Observation<Value> {
    match condition {
        TypedIfCondition::Bool(condition) => expression(&condition.node, scope),
        TypedIfCondition::Is { name, original_type, abi, .. } if scope.resource_details.is_some() => {
            let binding = scope.bindings.get(name.as_str()).ok_or("unbound ABI probe receiver")?;
            if binding.ty != resolved_type(original_type)? {
                return Err("ABI probe changes the original receiver type".into());
            }
            local_abi(abi, scope)?;
            let methods = abi.methods.iter().map(|method| method.name.as_str()).collect::<Vec<_>>();
            Ok(json!({
                "kind": "has-abi", "type": "bool", "methods": methods,
                "receiver": { "kind": binding.kind, "name": name.as_str(), "type": binding.ty },
            }))
        }
        _ => Err("expected a checked Boolean or ABI probe condition".into()),
    }
}

fn block(body: &TypedBlock, outer: &Scope) -> Observation<Value> {
    block_contents(&body.statements, body.tail_expression.as_ref().map(|tail| &tail.node), outer)
}

fn block_contents(body: &[TypedStatement], tail: Option<&TypedExpr>, outer: &Scope) -> Observation<Value> {
    let mut scope = outer.clone();
    let mut statements = Vec::new();
    for (position, statement) in body.iter().enumerate() {
        let trailing = position + 1 < body.len() || tail.is_some();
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
                scope.pattern_places.remove(name);
                scope
                    .bindings
                    .insert(name.to_owned(), Binding { kind: "local", ty });
            }
            TypedStatement::VariableDeclaration { pattern, value, else_branch: Some(fallback), .. }
                if scope.whole_body
                    && matches!(value.node.ty, Type::Enum(_))
                    && matches!(pattern, TypedPattern::Tuple { .. } | TypedPattern::Struct { .. } | TypedPattern::Constant { .. }) =>
            {
                let mut success_scope = scope.clone();
                success_scope.pattern_depth += 1;
                let mut pattern_facts = PatternFacts::default();
                checked_pattern(pattern, &value.node.ty, &[], &mut pattern_facts, &mut success_scope)?;
                let success = block_contents(&body[position + 1..], tail, &success_scope)?;
                let fallback = block(fallback, &scope)?;
                let result = json!({
                    "kind": "match",
                    "type": success["result"]["type"],
                    "subject": expression(&value.node, &scope)?,
                    "arms": [
                        { "tests": pattern_facts.tests, "bindings": pattern_facts.bindings, "body": success },
                        { "tests": [], "bindings": [], "body": fallback },
                    ],
                });
                return Ok(json!({ "statements": statements, "result": result }));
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
                match &expr.node.kind {
                    TypedExprKind::Yield { abis } => {
                        let abis = abis.iter().map(|abi| local_abi(abi, &scope))
                            .collect::<Observation<Vec<_>>>()?;
                        statements.push(json!({ "kind": "yield", "abis": abis }));
                    }
                    TypedExprKind::Error => {
                        if scope.whole_body && trailing {
                            return Err("checked statements after trap are outside the whole-body normalization".into());
                        }
                        statements.push(json!({ "kind": "trap" }));
                        return Ok(json!({ "statements": statements, "result": unit() }));
                    }
                    TypedExprKind::If { .. } if expr.node.ty == Type::Unit => {
                        statements.push(branch(&expr.node, &scope)?);
                    }
                    _ => statements.push(json!({
                        "kind": "discard", "value": literal_fact(&expr.node, &scope)?,
                    })),
                }
            }
            TypedStatement::While { condition, body } => {
                statements.push(json!({
                    "kind": "while", "condition": expression(&condition.node, &scope)?,
                    "body": block(body, &scope)?,
                }));
            }
            TypedStatement::TryWith { subject, effects } if scope.whole_body => {
                let subject = block(subject, &scope)?;
                let handlers = effects.iter().map(|handler| checked_handler(handler, &scope))
                    .collect::<Observation<Vec<_>>>()?;
                statements.push(json!({ "kind": "try-with", "subject": subject, "handlers": handlers }));
            }
            TypedStatement::Return(value) => {
                let value = match value {
                    Some(value) => literal_fact(&value.node, &scope)?,
                    None => unit(),
                };
                statements.push(json!({ "kind": "return", "value": value }));
                if scope.whole_body && trailing {
                    let unreachable = block_contents(&body[position + 1..], tail, &scope)?;
                    return Ok(json!({ "statements": statements, "result": unit(), "unreachable": unreachable }));
                }
                return Ok(json!({ "statements": statements, "result": unit() }));
            }
            TypedStatement::Resume => {
                statements.push(json!({ "kind": "resume" }));
                if scope.whole_body && trailing {
                    let unreachable = block_contents(&body[position + 1..], tail, &scope)?;
                    return Ok(json!({ "statements": statements, "result": unit(), "unreachable": unreachable }));
                }
            }
            _ => return Err("statement is outside the checked facts projection".into()),
        }
    }
    let result = match tail {
        Some(tail) if let TypedExprKind::Block(inner) = &tail.kind => {
            let mut nested = block(inner, &scope)?;
            let Value::Array(inner_statements) = nested["statements"].take() else {
                return Err("expected checked block statements".into());
            };
            statements.extend(inner_statements);
            nested["result"].take()
        }
        Some(tail) if tail.ty == Type::Unit && matches!(tail.kind, TypedExprKind::If { .. }) =>
        {
            statements.push(branch(tail, &scope)?);
            unit()
        }
        Some(tail) if scope.exact_integer_tails => literal_fact(tail, &scope)?,
        Some(tail) => expression(tail, &scope)?,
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

fn parameter_fact(parameter: &TypedFunctionParam) -> Observation<Value> {
    Ok(json!({ "name": parameter.name.as_str(), "type": resolved_type(&parameter.ty)? }))
}

fn effect_spelling(source: &str) -> Observation<String> {
    // These exact originals use single ASCII capitalized words for ABI and effect names.
    let mut characters = source.bytes();
    if !characters.next().is_some_and(|letter| letter.is_ascii_alphabetic())
        || !characters.all(|letter| letter.is_ascii_lowercase())
    {
        return Err(format!("effect name requires a component spelling projection: {source}").into());
    }
    Ok(source.to_ascii_lowercase())
}

fn effect_declaration(abi: &AbiType, declaration: &TypedAbiMethodDecl) -> Observation<Value> {
    let parameters = declaration.ty.params.iter().map(parameter_fact).collect::<Observation<Vec<_>>>()?;
    Ok(json!({
        "kind": "effect",
        "effect": { "abi": effect_spelling(abi.name.as_str())?, "name": effect_spelling(declaration.name.as_str())? },
        "parameters": parameters, "result": resolved_type(&declaration.ty.result)?,
    }))
}

fn resolved_effect<'a>(signature: &FunctionType, scope: &'a Scope<'_>) -> Observation<&'a Value> {
    let (FunctionKind::Raise, Some(StaticFunction::Named(id))) = (signature.kind, &signature.callee) else {
        return Err("expected a checked effect declaration identity".into());
    };
    scope.resource_details.and_then(|details| details.effects.get(id))
        .ok_or_else(|| "effect identity is absent from the checked module".into())
}

fn checked_handler(handler: &TypedEffectHandler, outer: &Scope) -> Observation<Value> {
    let effect = resolved_effect(&handler.ty, outer)?;
    let result = resolved_type(&handler.ty.result)?;
    if handler.params.len() != handler.ty.params.len() || effect["result"] != result {
        return Err("checked handler differs from its effect signature".into());
    }
    let mut scope = outer.clone();
    // A fresh frame makes every accepted lexical read prove it requires no enclosing capture.
    scope.bindings.clear();
    scope.pattern_places.clear();
    scope.pattern_depth = 0;
    let parameters = handler.params.iter().zip(&handler.ty.params).map(|(binder, parameter)| {
        let TypedPattern::Binding(name) = binder else {
            return Err("unsupported checked handler binder".into());
        };
        let name = name.as_str();
        let ty = resolved_type(&parameter.ty)?;
        scope.bindings.insert(name.to_owned(), Binding { kind: "parameter", ty: ty.clone() });
        Ok(json!({ "name": name, "type": ty }))
    }).collect::<Observation<Vec<_>>>()?;
    let formals = effect["parameters"].as_array().ok_or("expected checked effect parameters")?;
    if !formals.iter().map(|parameter| &parameter["type"]).eq(parameters.iter().map(|parameter| &parameter["type"])) {
        return Err("checked handler binders differ from the effect formals".into());
    }
    let body = block(&handler.body, &scope)?;
    Ok(json!({
        "effect": effect["effect"], "parameters": parameters, "result": result, "captures": [], "body": body,
    }))
}

fn abi_facts(abi: &AbiType) -> Observation<Value> {
    let methods = abi.methods.iter().map(|method| {
        let parameters = method.ty.params.iter().map(parameter_fact).collect::<Observation<Vec<_>>>()?;
        Ok(json!({ "name": method.name.as_str(), "parameters": parameters, "result": resolved_type(&method.ty.result)? }))
    }).collect::<Observation<Vec<_>>>()?;
    Ok(json!({ "kind": "abi", "name": abi.name.as_str(), "methods": methods }))
}

fn storage_facts(utxo: &TypedUtxoDef, outer: &Scope) -> Observation<Value> {
    let mut scope = outer.clone();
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
    let mut private_methods = Vec::new();
    let mut implementations = Vec::new();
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
            TypedUtxoPart::Function(member) if scope.whole_body && member.export.is_none() => {
                let mut fact = function(member, &scope)?;
                fact["index"] = json!(private_methods.len());
                private_methods.push(fact);
            }
            TypedUtxoPart::AbiImpl { abi, parts, .. } => {
                let owner = local_abi(abi, &scope)?;
                let method_order: Vec<_> = abi.methods.iter().map(|method| method.name.as_str()).collect();
                let methods = parts.iter().map(|method| function(method, &scope)).collect::<Observation<Vec<_>>>()?;
                implementations.push(json!({ "abi": owner, "methodOrder": method_order, "methods": methods }));
            }
            _ => return Err("expected a checked UTXO constructor, public method, or ABI implementation".into()),
        }
    }
    let mut facts = json!({ "kind": "utxo", "name": utxo.name.as_str(), "fields": fields, "constructors": constructors });
    if !public_methods.is_empty() {
        facts["publicMethods"] = json!(public_methods);
    }
    if !private_methods.is_empty() {
        facts["privateMethods"] = json!(private_methods);
    }
    if !implementations.is_empty() {
        facts["implementations"] = json!(implementations);
    }
    Ok(facts)
}

fn token_facts(token: &TypedTokenDef, outer: &Scope) -> Observation<Value> {
    let mut scope = outer.clone();
    let mut fields = Vec::new();
    for part in &token.parts {
        if let TypedTokenPart::Storage(globals) = part {
            for field in globals {
                let name = field.name.as_str();
                let ty = resolved_type(&field.ty)?;
                fields.push(json!({ "name": name, "type": ty, "indexed": field.indexed }));
                scope.bindings.insert(name.to_owned(), Binding { kind: "storage", ty });
            }
        }
    }
    let mut members = Vec::new();
    let token_abi = Type::token();
    for part in &token.parts {
        match part {
            TypedTokenPart::Storage(_) => {}
            TypedTokenPart::Function(member) => {
                let role = match member.export {
                    Some(FunctionExport::TokenMint) => "mint",
                    Some(FunctionExport::TokenBurn) => "burn",
                    _ => return Err("expected a checked token mint or burn function".into()),
                };
                let mut fact = function(member, &scope)?;
                fact["kind"] = json!(role);
                members.push(fact);
            }
            TypedTokenPart::AbiImpl { abi, parts, .. } if abi == &token_abi => {
                for member in parts {
                    let declaration = abi.methods.iter().find(|method| method.name == member.name)
                        .ok_or("token callback has no built-in ABI declaration")?;
                    let role = match declaration.id {
                        NameId::TOKEN_ATTACH => "attach",
                        NameId::TOKEN_DETACH => "detach",
                        _ => return Err("unexpected built-in Token ABI method".into()),
                    };
                    let mut fact = function(member, &scope)?;
                    fact["kind"] = json!(role);
                    members.push(fact);
                }
            }
            _ => return Err("expected a checked implementation of the built-in Token ABI".into()),
        }
    }
    Ok(json!({ "kind": "token", "name": token.name.as_str(), "fields": fields, "members": members }))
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

fn token_targets<'a>(definitions: &'a [TypedDefinition], targets: &mut ResourceTargets<'a>) {
    for definition in definitions {
        let TypedDefinition::Token(token) = definition else {
            continue;
        };
        for part in &token.parts {
            let TypedTokenPart::Function(member) = part else {
                continue;
            };
            let kind = match member.export {
                Some(FunctionExport::TokenMint) => MemberKind::TokenMint,
                Some(FunctionExport::TokenBurn) => MemberKind::TokenBurn,
                _ => continue,
            };
            targets.insert(member.id, MemberTarget {
                owner: token.name.as_str(),
                owner_id: token.ty.id,
                name: member.name.as_str(),
                kind,
            });
        }
    }
}

fn abi_declarations(definitions: &[TypedDefinition]) -> AbiDeclarations<'_> {
    definitions.iter().filter_map(|definition| match definition {
        TypedDefinition::Abi(abi) => Some((abi.ty.name.as_str(), abi.ty.as_ref())),
        _ => None,
    }).collect()
}

fn checked_imports(
    definitions: &[TypedDefinition], checked: &TypedModuleGraph,
    workspace: &Path, details: &mut ResourceDetails,
) -> Observation<Vec<Value>> {
    let mut imports = Vec::new();
    for definition in definitions {
        let TypedDefinition::Import(import) = definition else { continue; };
        for item in &import.items {
            let name = item.imported.as_str();
            let local = item.local.as_str();
            match (&import.from, &item.ty, import.module) {
                (ImportSource::Wit { .. }, Type::Function(ty), None) if ty.kind == FunctionKind::Runtime => {
                    let Some(StaticFunction::Named(id)) = ty.callee else {
                        return Err("expected a resolved WIT runtime declaration".into());
                    };
                    let target = json!({ "kind": "wit-function", "interface": import.from.to_string(), "name": name });
                    let parameters = ty.params.iter().map(|param| resolved_type(&param.ty)).collect::<Observation<Vec<_>>>()?;
                    imports.push(json!({ "local": local, "target": target, "parameters": parameters, "result": resolved_type(&ty.result)? }));
                    details.imports.insert(id, target);
                }
                (ImportSource::Wit { .. }, Type::Record(_), None) => {
                    let target = json!({ "kind": "wit-type", "interface": import.from.to_string(), "name": name });
                    imports.push(json!({ "local": local, "target": target, "shape": resolved_type(&item.ty)? }));
                }
                (ImportSource::Path(_), Type::Function(ty), Some(module)) => {
                    let linked = checked.module(module);
                    let TypedModuleContents::Wasm(wasm) = &linked.contents else {
                        return Err("expected a checked Wasm dependency".into());
                    };
                    let Some(StaticFunction::Named(id)) = ty.callee else {
                        return Err("expected a resolved Wasm export".into());
                    };
                    let (export, _) = wasm.functions.get(&id).ok_or("import target is absent from the checked Wasm module")?;
                    let artifact = linked.abs_path.strip_prefix(workspace)?.to_str().ok_or("expected a UTF-8 artifact path")?;
                    let target = json!({ "kind": "wasm-export", "artifact": artifact, "export": export });
                    let parameters = ty.params.iter().map(|param| resolved_type(&param.ty)).collect::<Observation<Vec<_>>>()?;
                    imports.push(json!({ "local": local, "target": target, "parameters": parameters, "result": resolved_type(&ty.result)? }));
                    details.imports.insert(id, target);
                }
                _ => return Err("import is outside the checked boundary projection".into()),
            }
        }
    }
    Ok(imports)
}

fn test_facts(test: &TypedTestDef, ordinal: usize, scope: &Scope) -> Observation<Value> {
    let description = test.description.as_ref().map(|name| name.value.as_str());
    Ok(json!({
        "kind": "test", "ordinal": ordinal, "description": description,
        "body": block(&test.body, scope)?,
    }))
}

fn whole_definition_facts(definitions: &[TypedDefinition], scope: &Scope) -> Observation<Vec<Value>> {
    let mut facts = Vec::new();
    let mut test_ordinal = 0;
    for definition in definitions {
        let fact = match definition {
            TypedDefinition::Function(routine) => function(routine, scope)?,
            TypedDefinition::Utxo(utxo) => storage_facts(utxo, scope)?,
            TypedDefinition::Token(token) => token_facts(token, scope)?,
            TypedDefinition::Abi(abi) => {
                for declaration in abi.functions.iter().filter(|function| function.ty.kind == FunctionKind::Raise) {
                    let effect = scope.resource_details.and_then(|details| details.effects.get(&declaration.id))
                        .ok_or("effect identity is absent from the checked module")?;
                    facts.push(effect.clone());
                }
                abi_facts(&abi.ty)?
            }
            TypedDefinition::Struct(record) => json!({
                "kind": "record", "name": record.ty.name.as_str(), "fields": record_fields(&record.ty)?,
            }),
            TypedDefinition::Enum(ty) => json!({
                "kind": "enum", "name": ty.ty.name.as_str(), "variants": enum_variants(&ty.ty)?,
            }),
            TypedDefinition::Test(test) => {
                let fact = test_facts(test, test_ordinal, scope)?;
                test_ordinal += 1;
                fact
            }
            // The separately reported import bindings describe the checked dependencies.
            TypedDefinition::Contract | TypedDefinition::Import(_) => continue,
        };
        facts.push(fact);
    }
    Ok(facts)
}

fn checked_selection(path: &Path, names: &[String], resources: bool, workspace: Option<&Path>) -> Observation<Value> {
    let (graph, id) = ModuleGraph::from_entry(&mut FileSystem::new(), path)
        .map_err(|errors| format!("native graph unavailable: {errors:?}"))?;
    let checked = typecheck_modules(&graph, TypecheckOptions { capture_traces: true })
        .map_err(|errors| format!("native check failed: {errors:?}"))?;
    let TypedModuleContents::Starstream(program) = &checked.module(id).contents else {
        return Err("expected a checked Starstream entry".into());
    };
    let definitions = &program.definitions;
    let mut targets = resource_targets(definitions);
    let abis = abi_declarations(definitions);
    let mut details = ResourceDetails::default();
    if resources {
        token_targets(definitions, &mut targets);
        for definition in definitions {
            if let TypedDefinition::Abi(abi) = definition {
                for event in abi.functions.iter().filter(|function| function.ty.kind == FunctionKind::Emit) {
                    details.events.insert(event.id, json!({ "abi": abi.ty.name.as_str(), "name": event.name.as_str() }));
                }
                if names.is_empty() {
                    for declaration in abi.functions.iter().filter(|function| function.ty.kind == FunctionKind::Raise) {
                        details.effects.insert(declaration.id, effect_declaration(&abi.ty, declaration)?);
                    }
                }
            } else if let TypedDefinition::Function(function) = definition {
                details.routines.insert(function.id, function.name.as_str());
            } else if let TypedDefinition::Utxo(utxo) = definition && names.is_empty() {
                let private = utxo.parts.iter().filter_map(|part| match part {
                    TypedUtxoPart::Function(member) if member.export.is_none() => Some(member),
                    _ => None,
                });
                for (index, member) in private.enumerate() {
                    details.private_methods.insert(member.id, json!({
                        "owner": utxo.name.as_str(), "name": member.name.as_str(), "index": index,
                    }));
                }
            }
        }
    }
    let imports = workspace.map(|root| checked_imports(definitions, &checked, root, &mut details)).transpose()?;
    let mut scope = Scope::new(&targets, &abis);
    scope.exact_integer_tails = true;
    scope.resource_details = resources.then_some(&details);
    if names.is_empty() {
        let workspace = workspace.ok_or("whole-body comparison requires a module workspace")?;
        let module_path = &checked.module(id).abs_path;
        let module = module_path.strip_prefix(workspace)?.to_str().ok_or("expected a UTF-8 module path")?;
        scope.whole_body = true;
        return Ok(json!({ "module": module, "imports": imports, "definitions": whole_definition_facts(definitions, &scope)? }));
    }
    let mut facts = names.iter().map(|name| {
        let mut matches = definitions.iter().filter(|definition| match definition {
            TypedDefinition::Function(routine) => routine.name.as_str() == name,
            TypedDefinition::Token(token) if resources => token.name.as_str() == name,
            TypedDefinition::Utxo(utxo) if resources => utxo.name.as_str() == name,
            _ => false,
        });
        let selected = matches.next().filter(|_| matches.next().is_none())
            .ok_or_else(|| format!("expected one selected checked definition {name}"))?;
        match selected {
            TypedDefinition::Function(routine) => function(routine, &scope),
            TypedDefinition::Token(token) => token_facts(token, &scope),
            TypedDefinition::Utxo(utxo) => storage_facts(utxo, &scope),
            _ => unreachable!(),
        }
    }).collect::<Observation<Vec<_>>>()?;
    if let Some(imports) = imports {
        Ok(json!({ "imports": imports, "definitions": facts }))
    } else if resources {
        Ok(json!(facts))
    } else {
        Ok(facts.remove(0))
    }
}

fn checked_workspace(root: &Path) -> Observation<Value> {
    let root = root.canonicalize()?;
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &root)
        .map_err(|errors| format!("native workspace unavailable: {errors:?}"))?;
    let checked = typecheck_modules(&graph, TypecheckOptions::default())
        .map_err(|failure| format!("native workspace check failed: {failure:?}"))?;
    let entries = checked.contract_entries()
        .map(|id| checked.module(id).abs_path.strip_prefix(&root))
        .collect::<Result<Vec<_>, _>>()?;
    let programs = checked.modules.iter().map(|module| {
        let path = module.abs_path.strip_prefix(&root)?.to_str().ok_or("invalid module path")?;
        let TypedModuleContents::Starstream(program) = &module.contents else {
            return Err("expected a checked source module".into());
        };
        Ok((path, program.definitions.as_slice()))
    }).collect::<Observation<Vec<_>>>()?;

    let mut resources = ResourceTargets::new();
    let mut details = ResourceDetails::default();
    let mut targets = WorkspaceTargets::new();
    for &(module, definitions) in &programs {
        for (id, member) in resource_targets(definitions) {
            if targets.insert(id, WorkspaceTarget { module, kind: "resource-member" }).is_some() {
                return Err("duplicate workspace resource identity".into());
            }
            resources.insert(id, member);
        }
        for definition in definitions {
            if let TypedDefinition::Function(function) = definition {
                let name = function.name.as_str();
                let kind = match function.export {
                    None => "Helper",
                    Some(FunctionExport::Script) => "Coordinator",
                    _ => return Err("unexpected top-level function role".into()),
                };
                if targets.insert(function.id, WorkspaceTarget { module, kind }).is_some() {
                    return Err("duplicate workspace routine identity".into());
                }
                details.routines.insert(function.id, name);
            } else if let TypedDefinition::Abi(abi) = definition {
                for event in abi.functions.iter().filter(|function| function.ty.kind == FunctionKind::Emit) {
                    details.events.insert(event.id, json!({
                        "module": module, "abi": abi.ty.name.as_str(), "name": event.name.as_str(),
                    }));
                }
            }
        }
    }
    let modules = programs.into_iter().map(|(id, definitions)| {
        let abis = abi_declarations(definitions);
        let mut scope = Scope::new(&resources, &abis);
        scope.exact_integer_tails = true;
        scope.resource_details = Some(&details);
        scope.workspace_targets = Some(&targets);
        scope.whole_body = true;
        let mut test_ordinal = 0;
        let bodies = definitions.iter().filter_map(|definition| match definition {
            TypedDefinition::Function(routine) => Some(function(routine, &scope)),
            TypedDefinition::Utxo(utxo) => Some(storage_facts(utxo, &scope)),
            TypedDefinition::Test(test) => {
                let fact = test_facts(test, test_ordinal, &scope);
                test_ordinal += 1;
                Some(fact)
            }
            _ => None,
        }).collect::<Observation<Vec<_>>>()?;
        Ok(json!({ "id": id, "bodies": bodies }))
    }).collect::<Observation<Vec<_>>>()?;
    Ok(json!({ "entries": entries, "modules": modules }))
}

fn main() -> Observation<()> {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    if let [mode, root] = args.as_slice() && mode == "--workspace-bodies" {
        serde_json::to_writer(io::stdout().lock(), &checked_workspace(Path::new(root))?)?;
        return Ok(());
    }
    if let [mode, workspace, path] = args.as_slice()
        && mode == "--whole"
    {
        let workspace = Path::new(workspace).canonicalize()?;
        serde_json::to_writer(io::stdout().lock(), &checked_selection(Path::new(path), &[], true, Some(&workspace))?)?;
        return Ok(());
    }
    if let [mode, workspace, path, names @ ..] = args.as_slice()
        && mode == "--linked" && !names.is_empty()
    {
        let workspace = Path::new(workspace).canonicalize()?;
        serde_json::to_writer(io::stdout().lock(), &checked_selection(Path::new(path), names, true, Some(&workspace))?)?;
        return Ok(());
    }
    if let [mode, path, names @ ..] = args.as_slice()
        && ((mode == "--routine" && names.len() == 1) || (mode == "--resources" && !names.is_empty()))
    {
        serde_json::to_writer(io::stdout().lock(), &checked_selection(Path::new(path), names, mode == "--resources", None)?)?;
        return Ok(());
    }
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
    let abis = abi_declarations(definitions);
    let outer = Scope::new(&targets, &abis);
    let facts = definitions
        .iter()
        .map(|definition| match definition {
            TypedDefinition::Function(helper) if helper.export.is_none() || helper.export == Some(FunctionExport::Script) => function(helper, &outer),
            TypedDefinition::Struct(record) => Ok(json!({
                "kind": "record", "name": record.ty.name.as_str(), "fields": record_fields(&record.ty)?,
            })),
            TypedDefinition::Abi(abi) => abi_facts(&abi.ty),
            TypedDefinition::Utxo(utxo) => storage_facts(utxo, &outer),
            _ => Err("expected a checked helper or UTXO".into()),
        })
        .collect::<Observation<Vec<_>>>()?;
    if facts.is_empty() {
        return Err("expected a checked helper or UTXO".into());
    }
    serde_json::to_writer(io::stdout().lock(), &facts)?;
    Ok(())
}
