//! Observe types and resolved references before native code generation.

use serde_json::{Value, json};
use starstream_types::{
    BinaryOp, EnumType, EnumVariantKind, FunctionExport, FunctionKind, Literal, RecordFieldType,
    Type, TypedBlock, TypedDefinition, TypedExpr, TypedExprKind, TypedFunctionDef,
    TypedIfCondition, TypedPattern, TypedStatement, TypedTokenDef, TypedTokenPart, TypedUtxoDef,
    TypedUtxoPart, UnaryOp,
};

type Observation<T> = Result<T, Box<dyn std::error::Error>>;

#[derive(Clone, Copy)]
enum Reference {
    Argument(usize),
    Local(usize),
    Storage,
    Script,
}

type Bindings = [(String, Reference)];

pub fn observe(inputs: &Value) -> Observation<Value> {
    if inputs
        .get("catalog")
        .is_some_and(|catalog| !catalog.is_null())
    {
        return Ok(json!({
            "end": "could-not-apply",
            "reason": "custom host WIT catalog is outside standalone native typecheck",
            "readings": [],
        }));
    }
    let Some(source) = inputs["pgm"]["$text"].as_str() else {
        return Ok(json!({
            "end": "could-not-apply",
            "reason": "pre-parsed JSON AST input is outside standalone native typecheck",
            "readings": [],
        }));
    };
    let program = match super::execution::typecheck(source) {
        Ok(program) => program,
        Err(answer) => return Ok(answer),
    };

    let scripts = program
        .definitions
        .iter()
        .filter_map(|definition| match definition {
            TypedDefinition::Function(script) if script.export == Some(FunctionExport::Script) => {
                Some((script.name.as_str().to_owned(), Reference::Script))
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    let mut events = Vec::new();
    let mut effects = Vec::new();
    for definition in &program.definitions {
        if let TypedDefinition::Abi(abi) = definition {
            for method in &abi.functions {
                match method.ty.kind {
                    FunctionKind::Emit => {
                        let (parameters, _) = parameters(&method.ty.params)?;
                        events.push(json!({"Event": {
                            "declaration": {"AbiEvent": {
                                "abi": abi.ty.name.as_str(),
                                "module": "",
                                "name": method.name.as_str(),
                            }},
                            "parameters": parameters,
                        }}));
                    }
                    FunctionKind::Raise => {
                        let (parameters, _) = parameters(&method.ty.params)?;
                        effects.push(json!({"Effect": {
                            "effect": {"Abi": {
                                "abi": component_name(abi.ty.name.as_str()),
                                "declaration": {"AbiEffect": {
                                    "abi": abi.ty.name.as_str(),
                                    "module": "",
                                    "name": method.name.as_str(),
                                }},
                                "name": component_name(method.name.as_str()),
                            }},
                            "parameters": parameters,
                            "result": result_type(&method.ty.result)?,
                        }}));
                    }
                    _ => {}
                }
            }
        }
    }
    let mut definitions = events;
    definitions.extend(effects);
    for definition in &program.definitions {
        definitions.push(project_definition(definition, &scripts)?);
    }
    let mut cells = json!({"outcome": "completed", "reason": "", "typed_program": {"Definitions": {"definitions": definitions}}});
    if inputs["component_exports"].as_bool() == Some(true) {
        cells["exports"] = Value::Array(scripts.iter().map(|(name, _)| {
            json!({"name": name, "spelling": starstream_to_wasm::to_kebab_case(name)})
        }).collect());
    }
    Ok(json!({"end": "final", "cells": cells, "readings": []}))
}

fn project_definition(definition: &TypedDefinition, scripts: &Bindings) -> Observation<Value> {
    match definition {
        TypedDefinition::Contract => Ok(json!("Contract")),
        TypedDefinition::Function(script) if script.export == Some(FunctionExport::Script) => {
            Ok(json!({"Script": function(script, scripts)?}))
        }
        TypedDefinition::Function(helper) if helper.export.is_none() => {
            Ok(json!({"Helper": function(helper, scripts)?}))
        }
        TypedDefinition::Test(test) => {
            let description = match &test.description {
                Some(description) => json!({"Named": {"value": description.value.as_str()}}),
                None => json!("Anonymous"),
            };
            Ok(
                json!({"Test": {"description": description, "body": block(&test.body, &Vec::new(), &mut 0)?}}),
            )
        }
        TypedDefinition::Struct(record) => Ok(json!({"Aggregate": {
            "name": record.ty.name.as_str(),
            "shape": {"Record": {"fields": record_fields(&record.ty.fields)?}},
        }})),
        TypedDefinition::Enum(sum) => Ok(json!({"Aggregate": {
            "name": sum.ty.name.as_str(),
            "shape": enum_shape(&sum.ty)?,
        }})),
        TypedDefinition::Utxo(utxo) => resource(utxo),
        TypedDefinition::Token(token) => token_definition(token),
        TypedDefinition::Abi(abi) => {
            let methods = abi
                .ty
                .methods
                .iter()
                .map(|method| {
                    let (parameters, _) = parameters(&method.ty.params)?;
                    Ok(json!({"Method": {
                        "name": method.name.as_str(),
                        "parameters": parameters,
                        "result": result_type(&method.ty.result)?,
                    }}))
                })
                .collect::<Observation<Vec<_>>>()?;
            Ok(json!({"Abi": {"name": abi.ty.name.as_str(), "methods": methods}}))
        }
        _ => Err("declaration is outside the typed artifact observation".into()),
    }
}

fn token_definition(token: &TypedTokenDef) -> Observation<Value> {
    let mut fields = Vec::new();
    let mut members = Vec::new();
    let mut storage = Vec::new();
    for part in &token.parts {
        match part {
            TypedTokenPart::Storage(globals) => {
                for global in globals {
                    let name = global.name.as_str();
                    fields.push(json!({"Field": {"name": name, "ty": value_type(&global.ty)?, "indexed": global.indexed}}));
                    storage.push((name.to_owned(), Reference::Storage));
                }
            }
            TypedTokenPart::Function(function) => {
                let kind = match function.export {
                    Some(FunctionExport::TokenMint) => "Mint",
                    Some(FunctionExport::TokenBurn) => "Burn",
                    _ => "Helper",
                };
                members.push(token_member(function, kind, &storage)?);
            }
            TypedTokenPart::AbiImpl { abi, parts, .. } if abi.name.as_str() == "Token" => {
                for function in parts {
                    let kind = match function.name.as_str() {
                        "attach" => "Attach",
                        "detach" => "Detach",
                        _ => return Err("unexpected standard Token method".into()),
                    };
                    members.push(token_member(function, kind, &storage)?);
                }
            }
            TypedTokenPart::AbiImpl { .. } => {
                return Err("token ABI is outside the typed artifact observation".into());
            }
        }
    }
    Ok(json!({"Token": {"name": token.name.as_str(), "fields": fields, "members": members}}))
}

fn token_member(source: &TypedFunctionDef, kind: &str, storage: &Bindings) -> Observation<Value> {
    let mut member = function(source, storage)?;
    member["kind"] = json!(kind);
    Ok(json!({"Member": member}))
}

fn record_fields(fields: &[RecordFieldType]) -> Observation<Vec<Value>> {
    fields
        .iter()
        .map(|field| {
            Ok(json!({"Named": {
                "name": field.name.as_str(), "ty": value_type(&field.ty)?,
            }}))
        })
        .collect()
}

fn enum_shape(ty: &EnumType) -> Observation<Value> {
    let variants = ty
        .variants
        .iter()
        .map(|variant| {
            let payload = match &variant.kind {
                EnumVariantKind::Unit => json!("Unit"),
                EnumVariantKind::Tuple(members) => {
                    json!({"Tuple": {"members": value_types(members)?}})
                }
                EnumVariantKind::Struct(fields) => {
                    json!({"Record": {"fields": record_fields(fields)?}})
                }
            };
            Ok(json!({"Case": {"name": variant.name.as_str(), "payload": payload}}))
        })
        .collect::<Observation<Vec<_>>>()?;
    Ok(json!({"Enum": {"representation": "Variant", "variants": variants}}))
}

fn value_types(types: &[Type]) -> Observation<Value> {
    types.iter().try_rfold(json!("End"), |rest, head| {
        Ok(json!({"More": {"head": value_type(head)?, "rest": rest}}))
    })
}

fn value_type(ty: &Type) -> Observation<Value> {
    Ok(match ty {
        Type::Unit => json!("Unit"),
        Type::UtxoAny => json!("AnyUtxo"),
        Type::TokenAny => json!("AnyToken"),
        Type::Tuple(members) => json!({"Tuple": {"members": value_types(members)?}}),
        Type::Record(record) => json!({"Record": {"fields": record_fields(&record.fields)?}}),
        Type::Enum(sum) => enum_shape(sum)?,
        _ => json!(scalar(ty)?),
    })
}

fn resource(utxo: &TypedUtxoDef) -> Observation<Value> {
    let mut fields = Vec::new();
    let mut storage = Vec::new();
    for part in &utxo.parts {
        if let TypedUtxoPart::Storage(globals) = part {
            for global in globals {
                let name = global.name.as_str();
                fields.push(json!({"Field": {"name": name, "ty": result_type(&global.ty)?}}));
                storage.push((name.to_owned(), Reference::Storage));
            }
        }
    }

    let mut parts = Vec::new();
    for part in &utxo.parts {
        match part {
            TypedUtxoPart::Storage(_) => {}
            TypedUtxoPart::Function(member) => {
                let mut projected = function(member, &storage)?;
                let part = match member.export {
                    Some(FunctionExport::UtxoMain) => {
                        projected
                            .as_object_mut()
                            .ok_or("expected function fields")?
                            .remove("result");
                        json!({"Constructor": projected})
                    }
                    Some(FunctionExport::UtxoPublic) => {
                        json!({"PublicMethod": {"method": {"Method": projected}}})
                    }
                    _ => return Err("UTXO member is outside the typed artifact observation".into()),
                };
                parts.push(part);
            }
            TypedUtxoPart::AbiImpl {
                abi,
                parts: members,
                ..
            } => {
                let methods = members
                    .iter()
                    .map(|member| Ok(json!({"Method": function(member, &storage)?})))
                    .collect::<Observation<Vec<_>>>()?;
                let method_order = abi
                    .methods
                    .iter()
                    .map(|method| method.name.as_str())
                    .collect::<Vec<_>>();
                parts.push(json!({"AbiImplementation": {
                    "abi": {"Declared": {"module": "", "kind": "Abi", "name": abi.name.as_str()}},
                    "methods": methods,
                    "method_order": method_order,
                }}));
            }
        }
    }
    Ok(json!({"Utxo": {"name": utxo.name.as_str(), "fields": fields, "parts": parts}}))
}

type ParameterBindings = (Vec<Value>, Vec<(String, Reference)>);

fn parameters(source: &[starstream_types::TypedFunctionParam]) -> Observation<ParameterBindings> {
    let mut bindings = Vec::new();
    let mut parameters = Vec::new();
    for (slot, parameter) in source.iter().enumerate() {
        let name = parameter.name.as_str();
        bindings.push((name.to_owned(), Reference::Argument(slot)));
        parameters.push(match &parameter.ty {
            Type::UtxoAny => json!({"Value": {"name": name, "slot": slot, "ty": "AnyUtxo"}}),
            _ => json!({"Parameter": {"name": name, "slot": slot, "ty": scalar(&parameter.ty)?}}),
        });
    }
    Ok((parameters, bindings))
}

fn function(function: &TypedFunctionDef, storage: &Bindings) -> Observation<Value> {
    let (parameters, arguments) = parameters(&function.ty.params)?;
    let mut bindings = storage.to_vec();
    bindings.extend(arguments);
    Ok(json!({
        "name": function.name.as_str(),
        "parameters": parameters,
        "result": result_type(&function.ty.result)?,
        "body": block(&function.body, &bindings, &mut 0)?,
    }))
}

fn result_type(ty: &Type) -> Observation<String> {
    if ty == &Type::Unit {
        Ok("Unit".into())
    } else {
        scalar(ty)
    }
}

fn scalar(ty: &Type) -> Observation<String> {
    match ty {
        Type::Int(width) => Ok(format!("{width:?}")),
        Type::Bool => Ok("Bool".into()),
        _ => Err("expected a scalar type".into()),
    }
}

fn block(body: &TypedBlock, bindings: &Bindings, next_slot: &mut usize) -> Observation<Value> {
    statements(
        &body.statements,
        body.tail_expression.as_ref().map(|expr| &expr.node),
        bindings.to_vec(),
        next_slot,
    )
}

fn statements(
    remaining: &[TypedStatement],
    tail: Option<&TypedExpr>,
    mut bindings: Vec<(String, Reference)>,
    next_slot: &mut usize,
) -> Observation<Value> {
    let Some((statement, rest)) = remaining.split_first() else {
        return match tail {
            Some(tail) => tail_block(tail, &bindings, next_slot),
            None => Ok(json!({"Tail": {"value": "Unit"}})),
        };
    };
    match statement {
        TypedStatement::VariableDeclaration {
            public: false,
            mutable,
            pattern: TypedPattern::Binding(name),
            value,
            else_branch: None,
        } => {
            let initializer = expression(&value.node, &bindings)?;
            let slot = *next_slot;
            *next_slot += 1;
            bindings.push((name.as_str().to_owned(), Reference::Local(slot)));
            Ok(json!({"Let": {
                "name": name.as_str(), "slot": slot, "ty": scalar(&value.node.ty)?,
                "mutable": mutable, "value": initializer,
                "next": statements(rest, tail, bindings, next_slot)?,
            }}))
        }
        TypedStatement::Assignment { target, value } => {
            let reference = resolve(&bindings, target.as_str())?;
            let value = expression(&value.node, &bindings)?;
            let next = statements(rest, tail, bindings, next_slot)?;
            match reference {
                Reference::Local(slot) => {
                    Ok(json!({"Assign": {"slot": slot, "value": value, "next": next}}))
                }
                Reference::Storage => Ok(
                    json!({"StorageWrite": {"field": target.as_str(), "value": value, "next": next}}),
                ),
                Reference::Argument(_) | Reference::Script => {
                    Err("expected a local or storage assignment target".into())
                }
            }
        }
        TypedStatement::Expression(expr)
            if rest.is_empty()
                && tail.is_none()
                && matches!(
                    expr.node.kind,
                    TypedExprKind::If { .. } | TypedExprKind::Block(_)
                ) =>
        {
            tail_block(&expr.node, &bindings, next_slot)
        }
        TypedStatement::Expression(expr)
            if matches!(expr.node.kind, TypedExprKind::Yield { .. }) =>
        {
            let TypedExprKind::Yield { abis } = &expr.node.kind else {
                unreachable!()
            };
            let abis = abis
                .iter()
                .map(|abi| {
                    json!({"Declared": {"module": "", "kind": "Abi", "name": abi.name.as_str()}})
                })
                .collect::<Vec<_>>();
            Ok(
                json!({"Yield": {"abis": abis, "next": statements(rest, tail, bindings, next_slot)?}}),
            )
        }
        TypedStatement::Resume if rest.is_empty() && tail.is_none() => Ok(json!("Resume")),
        TypedStatement::Expression(expr) => Ok(json!({"Discard": {
            "value": expression(&expr.node, &bindings)?,
            "next": statements(rest, tail, bindings, next_slot)?,
        }})),
        TypedStatement::Return(None) => Ok(json!({"Return": {"value": "Unit"}})),
        TypedStatement::Return(Some(expr)) => {
            Ok(json!({"Return": {"value": expression(&expr.node, &bindings)?}}))
        }
        _ => Err("statement is outside the typed artifact observation".into()),
    }
}

fn tail_block(tail: &TypedExpr, bindings: &Bindings, next_slot: &mut usize) -> Observation<Value> {
    match &tail.kind {
        TypedExprKind::If {
            branches,
            else_branch,
        } => {
            let mut lowered = Vec::new();
            for (condition, yes) in branches {
                let TypedIfCondition::Bool(condition) = condition else {
                    return Err("expected a Boolean condition".into());
                };
                lowered.push((
                    expression(&condition.node, bindings)?,
                    block(yes, bindings, next_slot)?,
                ));
            }
            let mut no = match else_branch {
                Some(otherwise) => block(otherwise, bindings, next_slot)?,
                None => json!({"Tail": {"value": "Unit"}}),
            };
            for (condition, yes) in lowered.into_iter().rev() {
                no = json!({"If": {"condition": condition, "yes": yes, "no": no}});
            }
            Ok(no)
        }
        TypedExprKind::Block(body) => block(body, bindings, next_slot),
        _ => Ok(json!({"Tail": {"value": expression(tail, bindings)?}})),
    }
}

fn resolve(bindings: &Bindings, name: &str) -> Observation<Reference> {
    bindings
        .iter()
        .rev()
        .find(|(bound, _)| bound == name)
        .map(|(_, reference)| *reference)
        .ok_or("expected a resolved local or parameter".into())
}

fn expression(expr: &TypedExpr, bindings: &Bindings) -> Observation<Value> {
    match &expr.kind {
        TypedExprKind::Literal(Literal::Unit) => Ok(json!("Unit")),
        TypedExprKind::Literal(Literal::Boolean(value)) => Ok(json!({"Boolean": {"value": value}})),
        TypedExprKind::Literal(Literal::Integer(value)) => Ok(json!({"Integer": {
            "value": serde_json::to_value(value.value().ok_or("integer literal overflows")?)?,
            "ty": scalar(&expr.ty)?,
        }})),
        TypedExprKind::ScopedName {
            name,
            constant: None,
        } if name.len() == 1 => {
            let ty = scalar(&expr.ty)?;
            Ok(match resolve(bindings, name[0].as_str())? {
                Reference::Argument(slot) => json!({"Argument": {"slot": slot, "ty": ty}}),
                Reference::Local(slot) => json!({"Local": {"slot": slot, "ty": ty}}),
                Reference::Storage => json!({"StorageRead": {"field": name[0].as_str(), "ty": ty}}),
                Reference::Script => return Err("expected a value reference".into()),
            })
        }
        TypedExprKind::Call { callee, args } if !args.is_empty() => {
            let TypedExprKind::ScopedName {
                name,
                constant: None,
            } = &callee.node.kind
            else {
                return Err("expected a direct script call".into());
            };
            if name.len() != 1 || !matches!(resolve(bindings, name[0].as_str())?, Reference::Script)
            {
                return Err("expected a same-module script call".into());
            }
            let arguments = args
                .iter()
                .map(|arg| expression(&arg.node, bindings))
                .collect::<Observation<Vec<_>>>()?;
            Ok(json!({"Call": {
                "callee": {"Local": {"declaration": {"Declared": {
                    "module": "", "kind": "Coordinator", "name": name[0].as_str(),
                }}}},
                "arguments": arguments,
                "result": result_type(&expr.ty)?,
                "origin": "Unlocated",
            }}))
        }
        TypedExprKind::Disclose { expr } => {
            Ok(json!({"Disclose": {"value": expression(&expr.node, bindings)?}}))
        }
        TypedExprKind::Grouping(inner) => expression(&inner.node, bindings),
        TypedExprKind::Unary {
            op: UnaryOp::Negate,
            expr: operand,
        } => {
            if let TypedExprKind::Literal(Literal::Integer(literal)) = &operand.node.kind {
                let magnitude = literal.value().ok_or("integer literal overflows")?;
                return Ok(json!({"Integer": {
                    "value": serde_json::to_value(-magnitude)?,
                    "ty": scalar(&expr.ty)?,
                }}));
            }
            Ok(json!({"Negate": {
                "ty": scalar(&expr.ty)?,
                "operand": expression(&operand.node, bindings)?,
            }}))
        }
        TypedExprKind::Binary { op, left, right } => {
            let operator = match op {
                BinaryOp::Add => "Add",
                BinaryOp::Subtract => "Subtract",
                BinaryOp::Multiply => "Multiply",
                BinaryOp::Divide => "Divide",
                BinaryOp::Remainder => "Remainder",
                BinaryOp::BitAnd => "BitAnd",
                BinaryOp::BitXor => "BitXor",
                BinaryOp::BitOr => "BitOr",
                BinaryOp::ShiftLeft => "ShiftLeft",
                BinaryOp::ShiftRight => "ShiftRight",
                BinaryOp::Equal => "Equal",
                _ => return Err("operator is outside the typed artifact observation".into()),
            };
            Ok(json!({"Binary": {
                "op": operator,
                "ty": scalar(&expr.ty)?,
                "left": expression(&left.node, bindings)?,
                "right": expression(&right.node, bindings)?,
            }}))
        }
        _ => Err("expression is outside the typed artifact observation".into()),
    }
}

fn component_name(source: &str) -> String {
    let mut output = String::new();
    let mut previous_lower = false;
    let mut separator = false;
    for byte in source.bytes() {
        if byte.is_ascii_uppercase() {
            if previous_lower || separator {
                output.push('-');
            }
            output.push((byte + 32) as char);
            previous_lower = false;
            separator = false;
        } else if byte.is_ascii_lowercase() {
            if separator {
                output.push('-');
            }
            output.push(byte as char);
            previous_lower = true;
            separator = false;
        } else if byte.is_ascii_digit() {
            if output.is_empty() {
                output.push('x');
            }
            output.push(byte as char);
            previous_lower = false;
            separator = false;
        } else if matches!(byte, b'-' | b':' | b'_') {
            previous_lower = false;
            separator = !output.is_empty();
        } else {
            previous_lower = false;
        }
    }
    output
}
