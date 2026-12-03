//! Observe checked operations in the original event-bearing Wasm inputs.

use std::collections::BTreeMap;
use std::error::Error;
use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_compiler::{parse_program, typecheck_program};
use starstream_types::{
    FunctionExport, FunctionKind, Literal, NameId, StaticFunction, Type, TypedBlock,
    TypedDefinition, TypedExprKind, TypedStatement, TypedUtxoPart,
};

type Observation<T> = Result<T, Box<dyn Error>>;

fn observe(source: &str, module: &str) -> Observation<Value> {
    let parsed = parse_program(source);
    if parsed.has_errors() {
        return Err(format!("native parser failed: {:?}", parsed.errors()).into());
    }
    let checked = typecheck_program(
        parsed.program().ok_or("missing parsed program")?,
        Default::default(),
    )
    .map_err(|failure| format!("native checker failed: {:?}", failure.errors))?;

    let mut events = Vec::new();
    let mut events_by_id = BTreeMap::new();
    let mut callables = BTreeMap::new();
    let mut routines = Vec::new();
    for definition in &checked.program.definitions {
        match definition {
            TypedDefinition::Abi(abi) => {
                for declaration in abi
                    .functions
                    .iter()
                    .filter(|declaration| declaration.ty.kind == FunctionKind::Emit)
                {
                    let event = json!({
                        "module": module,
                        "abi": abi.ty.name.as_str(),
                        "name": declaration.name.as_str(),
                    });
                    events_by_id.insert(declaration.id, event.clone());
                    events.push(json!({
                        "event": event,
                        "parameters": declaration.ty.params.iter().map(|parameter| json!({
                            "name": parameter.name.as_str(),
                            "type": parameter.ty.compact_display().to_string(),
                        })).collect::<Vec<_>>(),
                    }));
                }
            }
            TypedDefinition::Function(function)
                if function.export == Some(FunctionExport::Script) =>
            {
                let identity = json!({"kind": "script", "name": function.name.as_str()});
                callables.insert(function.id, identity.clone());
                routines.push((identity, &function.body));
            }
            TypedDefinition::Test(test) => {
                let description = test.description.as_ref().ok_or("expected a named test")?;
                routines.push((
                    json!({"kind": "test", "name": description.value}),
                    &test.body,
                ));
            }
            TypedDefinition::Utxo(utxo) => {
                for part in &utxo.parts {
                    let TypedUtxoPart::Function(member) = part else {
                        return Err("expected a constructor or private method".into());
                    };
                    let kind = match member.export {
                        Some(FunctionExport::UtxoMain) => "utxo-constructor",
                        None => "utxo-private-method",
                        _ => return Err("unexpected UTXO routine role".into()),
                    };
                    let identity = json!({"kind": kind, "utxo": utxo.name.as_str(), "name": member.name.as_str()});
                    if member.export.is_none() {
                        callables.insert(member.id, identity.clone());
                    }
                    routines.push((identity, &member.body));
                }
            }
            other => return Err(format!("unexpected checked definition: {other:?}").into()),
        }
    }
    let routines = routines
        .into_iter()
        .map(|(routine, body)| {
            Ok(json!({
                "routine": routine,
                "operations": operations(body, &events_by_id, &callables)?,
            }))
        })
        .collect::<Observation<Vec<_>>>()?;
    Ok(json!({"events": events, "routines": routines}))
}

fn operations(
    body: &TypedBlock,
    events: &BTreeMap<NameId, Value>,
    callables: &BTreeMap<NameId, Value>,
) -> Observation<Vec<Value>> {
    if body.tail_expression.is_some() {
        return Err("expected a routine with an implicit unit return".into());
    }
    body.statements
        .iter()
        .map(|statement| {
            let TypedStatement::Expression(expression) = statement else {
                return Err("expected a checked expression statement".into());
            };
            let TypedExprKind::Call { callee, args } = &expression.node.kind else {
                return Err("expected a checked call".into());
            };
            let Type::Function(signature) = &callee.node.ty else {
                return Err("checked call target has no function type".into());
            };
            let Some(StaticFunction::Named(id)) = signature.callee.as_ref() else {
                return Err("checked call target has no declaration identity".into());
            };
            match signature.kind {
                FunctionKind::Emit => {
                    let event = events.get(id).ok_or("unresolved checked event")?;
                    let arguments = args
                        .iter()
                        .map(|argument| {
                            let TypedExprKind::Literal(Literal::Integer(literal)) =
                                &argument.node.kind
                            else {
                                return Err("expected a checked integer argument".into());
                            };
                            let value = literal.value().ok_or("invalid checked integer")?;
                            Ok(json!({
                                "kind": "integer",
                                "value": value.to_string(),
                                "type": argument.node.ty.compact_display().to_string(),
                            }))
                        })
                        .collect::<Observation<Vec<_>>>()?;
                    Ok(json!({"kind": "emit", "event": event, "arguments": arguments}))
                }
                FunctionKind::Normal if args.is_empty() && expression.node.ty == Type::Unit => {
                    let target = callables.get(id).ok_or("unresolved checked routine")?;
                    Ok(json!({"kind": "call", "target": target, "arguments": [], "result": "unit"}))
                }
                _ => Err("unexpected checked call kind or signature".into()),
            }
        })
        .collect()
}

fn main() -> Observation<()> {
    let entry = std::env::args().nth(1).ok_or("missing entry module name")?;
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    println!("{}", observe(&source, &entry)?);
    Ok(())
}
