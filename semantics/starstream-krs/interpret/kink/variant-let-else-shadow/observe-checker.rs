//! Observe the pinned checker's actual types at the fallback and successful reads.

use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_types::{
    TypedDefinition, TypedExpr, TypedExprKind, TypedIfCondition, TypedStatement,
};

fn reference(expr: &TypedExpr) -> Result<Value, String> {
    let TypedExprKind::ScopedName {
        name,
        constant: None,
    } = &expr.kind
    else {
        return Err("expected a typed variable read".into());
    };
    let [identifier] = name.as_slice() else {
        return Err("expected an unqualified variable read".into());
    };
    Ok(json!({ "name": identifier.as_str(), "type": expr.ty.to_string() }))
}

fn main() -> Result<(), String> {
    let path = std::env::args_os()
        .nth(1)
        .ok_or("missing shadow fixture path")?;
    let source = std::fs::read_to_string(path).map_err(|error| error.to_string())?;
    let parsed = parse_program(&source);
    if !parsed.errors().is_empty() {
        return Err(format!("parse errors: {:?}", parsed.errors()));
    }
    let checked = typecheck_program(
        parsed.program().ok_or("missing parsed program")?,
        TypecheckOptions::default(),
    )
    .map_err(|failure| format!("checker errors: {:?}", failure.errors))?;
    let routine = checked
        .program
        .definitions
        .iter()
        .find_map(|definition| match definition {
            TypedDefinition::Function(function) if function.name.as_str() == "choose" => {
                Some(function)
            }
            _ => None,
        })
        .ok_or("missing checked choose function")?;
    let fallback = routine
        .body
        .statements
        .iter()
        .find_map(|statement| match statement {
            TypedStatement::VariableDeclaration {
                else_branch: Some(fallback),
                ..
            } => Some(fallback),
            _ => None,
        })
        .ok_or("missing checked let-else fallback")?;
    let [TypedStatement::Return(Some(returned))] = fallback.statements.as_slice() else {
        return Err("expected fallback return".into());
    };
    let fallback_reference = match &returned.node.kind {
        TypedExprKind::If { branches, .. } => {
            let [(TypedIfCondition::Bool(condition), _)] = branches.as_slice() else {
                return Err("expected one checked Boolean fallback condition".into());
            };
            reference(&condition.node)?
        }
        _ => reference(&returned.node)?,
    };
    let success = routine
        .body
        .tail_expression
        .as_ref()
        .ok_or("missing successful tail")?;
    let parameter = routine
        .ty
        .params
        .iter()
        .find(|parameter| parameter.name.as_str() == "value")
        .ok_or("missing outer value parameter")?;
    println!(
        "{}",
        json!({
            "phase": "accepted",
            "parameter": { "name": parameter.name.as_str(), "type": parameter.ty.to_string() },
            "fallback": fallback_reference,
            "success": reference(&success.node)?,
        })
    );
    Ok(())
}
