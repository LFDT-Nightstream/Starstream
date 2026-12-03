//! Observe event binding and diagnostic codes from the pinned Starstream checker.

use std::error::Error;
use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_compiler::{parse_program, typecheck_program};
use starstream_types::{
    FunctionKind, StaticFunction, Type, TypedDefinition, TypedExprKind, TypedFunctionDef,
    TypedStatement,
};

type Observation<T> = Result<T, Box<dyn Error>>;

fn observe(source: &str) -> Observation<Value> {
    let parsed = parse_program(source);
    if parsed.has_errors() {
        return Err(format!("native parser failed: {:?}", parsed.errors()).into());
    }
    let checked = match typecheck_program(
        parsed.program().ok_or("missing parsed program")?,
        Default::default(),
    ) {
        Ok(checked) => checked,
        Err(failure) => {
            return Ok(json!({
                "phase": "type-rejected",
                "codes": failure.errors.iter().map(|error| error.error_code().to_string()).collect::<Vec<_>>(),
            }));
        }
    };

    let mut declarations = Vec::new();
    let mut helpers = Vec::new();
    for definition in &checked.program.definitions {
        match definition {
            TypedDefinition::Abi(abi) => declarations.extend(
                abi.functions
                    .iter()
                    .filter(|declaration| declaration.ty.kind == FunctionKind::Emit),
            ),
            TypedDefinition::Function(helper) => helpers.push(helper),
            _ => return Err("expected an ABI or helper declaration".into()),
        }
    }
    let events = declarations
        .iter()
        .map(|declaration| {
            json!({
                "name": declaration.name.as_str(),
                "parameters": declaration.ty.params.iter().map(|parameter| json!({
                    "name": parameter.name.as_str(),
                    "type": parameter.ty.compact_display().to_string(),
                })).collect::<Vec<_>>(),
            })
        })
        .collect::<Vec<_>>();
    let mut emissions = Vec::new();
    for helper in helpers {
        if helper.body.tail_expression.is_some() {
            return Err("expected a helper without a tail expression".into());
        }
        for statement in &helper.body.statements {
            let TypedStatement::Expression(expr) = statement else {
                return Err("expected an emission statement".into());
            };
            // Native lowering uses a generic checked call carrying the event function kind.
            let TypedExprKind::Call { callee, args } = &expr.node.kind else {
                return Err("expected a checked call".into());
            };
            let Type::Function(signature) = &callee.node.ty else {
                return Err("checked call target has no function type".into());
            };
            if signature.kind != FunctionKind::Emit {
                return Err("expected a call resolving to an event".into());
            }
            let Some(StaticFunction::Named(id)) = signature.callee else {
                return Err("event call target has no declaration identity".into());
            };
            let event = declarations
                .iter()
                .find(|event| event.id == id)
                .ok_or("event target does not bind to a checked declaration")?;
            emissions.push(json!({
                "helper": helper.name.as_str(),
                "event": event.name.as_str(),
                "arguments": args.iter().map(|arg| argument(helper, &arg.node)).collect::<Observation<Vec<_>>>()?,
            }));
        }
    }
    Ok(json!({ "phase": "accepted", "events": events, "emissions": emissions }))
}

fn argument(
    helper: &TypedFunctionDef,
    argument: &starstream_types::TypedExpr,
) -> Observation<Value> {
    let TypedExprKind::ScopedName {
        name,
        constant: None,
    } = &argument.kind
    else {
        return Err("expected a checked parameter reference in the emission".into());
    };
    let [name] = name.as_slice() else {
        return Err("expected a local parameter name".into());
    };
    let slot = helper
        .ty
        .params
        .iter()
        .position(|parameter| &parameter.name == name)
        .ok_or("event argument does not bind to a helper parameter")?;
    Ok(json!({ "slot": slot, "type": argument.ty.compact_display().to_string() }))
}

fn main() -> Observation<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    println!("{}", observe(&source)?);
    Ok(())
}
