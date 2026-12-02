//! Native parser observations in the syntax facet's term vocabulary.

use serde_json::{Value, json};
use starstream_types::{
    AbiDef, AbiPart, BinaryOp, Block, Definition, Expr, FunctionDef, FunctionExport, FunctionParam,
    IfCondition, ImportItems, ImportSource, IntegerLiteral, IntegerRadix, Literal, Pattern, Spanned, Statement,
    TypeAnnotation, UnaryOp, UtxoDef, UtxoPart,
};

type Projection<T> = Result<T, Box<dyn std::error::Error>>;

pub fn parse(inputs: &Value) -> Projection<Value> {
    observe(inputs, true)
}

pub fn acceptance(inputs: &Value) -> Projection<Value> {
    observe(inputs, false)
}

pub fn debug_program(inputs: &Value) -> Projection<Value> {
    let source = inputs["ast"]["$text"].as_str().ok_or("missing Starstream source")?;
    let parsed = starstream_compiler::parse_program(source);
    if parsed.has_errors() {
        return Ok(json!({
            "end": "rejected",
            "message": parsed.errors()[0].to_string(),
            "readings": [],
        }));
    }
    let program = parsed.into_program().ok_or("native parser produced no program")?;
    Ok(json!({ "end": "final", "cells": { "ast": format!("{program:#?}") }, "readings": [] }))
}

fn observe(inputs: &Value, project_ast: bool) -> Projection<Value> {
    let source = inputs["ast"]["$text"]
        .as_str()
        .ok_or("expected source text in inputs.ast")?;
    let (program, errors) = starstream_compiler::parse_program(source).into_output_errors();
    if !errors.is_empty() {
        return Ok(json!({
            "end": "rejected",
            "message": errors[0].to_string(),
            "readings": [],
        }));
    }

    if !project_ast && program.is_some() {
        return Ok(json!({"end": "final", "cells": {}, "readings": []}));
    }

    let program = program.ok_or("native parser returned neither a program nor an error")?;
    let mut definitions = program.definitions.iter().rev();
    let last = definitions
        .next()
        .ok_or("the AST projection needs a declaration")?;
    let mut ast = declaration(&last.node, source)?;
    for item in definitions {
        ast = json!({"More": {"head": declaration(&item.node, source)?, "rest": ast}});
    }
    Ok(json!({"end": "final", "cells": {"ast": ast}, "readings": []}))
}

fn declaration(definition: &Definition, source: &str) -> Projection<Value> {
    if let Definition::Contract = definition {
        return Ok(json!("Contract"));
    }
    if let Definition::Import(import) = definition {
        return match (&import.from, &import.items) {
            (ImportSource::Path(path), ImportItems::Namespace(namespace)) =>
                Ok(json!({"ImportNamespace": {"namespace": identifier(namespace.as_str()), "path": path.value}})),
            (ImportSource::Path(path), ImportItems::Named(items)) => match import_items(items) {
                Some(items) => Ok(json!({"ImportNames": {"items": items, "path": path.value}})),
                None => Ok(json!({"ImportDependency": {"path": path.value}})),
            },
            (ImportSource::Wit { namespace, package, interface: Some(interface) }, ImportItems::Named(items)) => {
                let items = import_items(items).ok_or("expected named WIT imports")?;
                Ok(json!({"ImportWit": {
                    "items": items, "namespace": identifier(namespace.as_str()), "package": identifier(package.as_str()),
                    "interface": identifier(interface.as_str()),
                }}))
            }
            _ => Err("import is outside the AST projection".into()),
        };
    }
    if let Definition::Utxo(definition) = definition {
        return utxo(definition, source);
    }
    if let Definition::Abi(definition) = definition {
        return abi(definition);
    }
    script(definition, source)
}

fn import_items(items: &[starstream_types::ImportNamedItem]) -> Option<Value> {
    let mut items = items.iter().rev().map(|item| {
        let name = identifier(item.imported.as_str());
        if item.imported.as_str() == item.local.as_str() {
            json!({"Named": {"name": name}})
        } else {
            json!({"Aliased": {"name": name, "local": identifier(item.local.as_str())}})
        }
    });
    let last = items.next()?;
    Some(items.fold(last, |rest, item| json!({"More": {"item": item, "rest": rest}})))
}

fn script(definition: &Definition, source: &str) -> Projection<Value> {
    let Definition::Function(FunctionDef {
        export: Some(FunctionExport::Script),
        name,
        params,
        return_type,
        body,
    }) = definition
    else {
        return Err("the AST projection supports script declarations".into());
    };
    let parameters = project_parameters(params)?;
    let name = identifier(name.as_str());
    let body = block(body, source)?;
    match (parameters, return_type) {
        (Some(parameters), Some(ty)) => Ok(
            json!({"Script": {"name": name, "parameters": parameters, "ty": annotation(ty)?, "body": body}}),
        ),
        (None, Some(ty)) => Ok(
            json!({"ScriptWithoutParameters": {"name": name, "ty": annotation(ty)?, "body": body}}),
        ),
        (Some(parameters), None) => {
            Ok(json!({"UnitScript": {"name": name, "parameters": parameters, "body": body}}))
        }
        (None, None) => Ok(json!({"UnitScriptWithoutParameters": {"name": name, "body": body}})),
    }
}

fn project_parameters(params: &[FunctionParam]) -> Projection<Option<Value>> {
    let mut parameters = None;
    for parameter in params.iter().rev() {
        if parameter.public {
            return Err("public parameters are outside the AST projection".into());
        }
        let name = identifier(parameter.name.as_str());
        let ty = annotation(&parameter.ty)?;
        parameters = Some(match parameters {
            Some(rest) => json!({"More": {"name": name, "ty": ty, "rest": rest}}),
            None => json!({"Last": {"name": name, "ty": ty}}),
        });
    }
    Ok(parameters)
}

fn abi(definition: &AbiDef) -> Projection<Value> {
    let mut signatures = None;
    for part in definition.parts.iter().rev() {
        let AbiPart::FnDecl(method) = part else {
            return Err("expected a method signature in the ABI".into());
        };
        if !method.params.is_empty() {
            return Err("ABI method parameters are outside the AST projection".into());
        }
        let name = identifier(method.name.as_str());
        let method = match &method.return_type {
            None => json!({"Unit": {"name": name}}),
            Some(result) => json!({"Value": {"name": name, "result": annotation(result)?}}),
        };
        signatures = Some(method_list(method, signatures));
    }
    Ok(json!({"Declare": {
        "name": identifier(definition.name.as_str()),
        "signatures": signatures.ok_or("expected an ABI signature")?,
    }}))
}

fn method_list(method: Value, rest: Option<Value>) -> Value {
    match rest {
        Some(rest) => json!({"More": {"method": method, "rest": rest}}),
        None => method,
    }
}

fn abi_implementation(name: &str, functions: &[FunctionDef], source: &str) -> Projection<Value> {
    let mut methods = None;
    for function in functions.iter().rev() {
        if !function.params.is_empty() {
            return Err("implementation parameters are outside the AST projection".into());
        }
        let name = identifier(function.name.as_str());
        let method = match &function.return_type {
            Some(result) => json!({"ValueBody": {
                "name": name, "result": annotation(result)?, "body": block(&function.body, source)?,
            }}),
            None if function.body.statements.is_empty()
                && function.body.tail_expression.is_none() =>
            {
                json!({"EmptyBody": {"name": name}})
            }
            None => json!({"UnitBody": {"name": name, "body": block(&function.body, source)?}}),
        };
        methods = Some(method_list(method, methods));
    }
    Ok(
        json!({"AbiImpl": {"abi": identifier(name), "methods": methods.ok_or("expected an ABI method body")?}}),
    )
}

fn utxo_member(member: Value, rest: Option<Value>) -> Value {
    match rest {
        Some(rest) => json!({"More": {"member": member, "rest": rest}}),
        None => member,
    }
}

fn utxo(definition: &UtxoDef, source: &str) -> Projection<Value> {
    let mut fields = None;
    let mut members = None;
    for part in definition.parts.iter().rev() {
        match part {
            UtxoPart::Storage(storage) if fields.is_none() => {
                for field in storage.iter().rev() {
                    let name = identifier(field.name.as_str());
                    let ty = annotation(&field.ty)?;
                    fields = Some(match fields {
                        Some(rest) => json!({"Another": {"name": name, "ty": ty, "rest": rest}}),
                        None => json!({"Last": {"name": name, "ty": ty}}),
                    });
                }
            }
            UtxoPart::Function(function) => {
                let name = identifier(function.name.as_str());
                let body = block(&function.body, source)?;
                let member = match (
                    &function.export,
                    project_parameters(&function.params)?,
                    &function.return_type,
                ) {
                    (Some(FunctionExport::UtxoMain), None, None) => {
                        json!({"Constructor": {"main": token("MainKeyword", "main"), "name": name, "body": body}})
                    }
                    (Some(FunctionExport::UtxoMain), Some(parameters), None) => {
                        json!({"ConstructorWithParameters": {"main": token("MainKeyword", "main"), "name": name, "parameters": parameters, "body": body}})
                    }
                    (Some(FunctionExport::UtxoPublic), None, None) => {
                        json!({"UnitMethod": {"name": name, "body": body}})
                    }
                    (Some(FunctionExport::UtxoPublic), None, Some(ty)) => {
                        json!({"Method": {"name": name, "ty": annotation(ty)?, "body": body}})
                    }
                    _ => return Err("UTXO member is outside the AST projection".into()),
                };
                members = Some(utxo_member(member, members));
            }
            UtxoPart::AbiImpl { abi, parts } => {
                members = Some(utxo_member(
                    abi_implementation(abi.as_str(), parts, source)?,
                    members,
                ));
            }
            _ => return Err("UTXO declaration has an unsupported part".into()),
        }
    }
    let members = members.ok_or("expected a UTXO member")?;
    let name = identifier(definition.name.as_str());
    Ok(match fields {
        Some(fields) => {
            json!({"WithStorage": {"name": name, "fields": fields, "members": members}})
        }
        None => json!({"WithoutStorage": {"name": name, "members": members}}),
    })
}

fn annotation(ty: &TypeAnnotation) -> Projection<Value> {
    match ty {
        TypeAnnotation::Named { name, generics } if name.len() == 1 && generics.is_empty() => {
            let sort = match name[0].as_str() {
                "bool" => "Bool".to_owned(),
                "i8" | "i16" | "i32" | "i64" | "u8" | "u16" | "u32" | "u64" => {
                    name[0].as_str().to_ascii_uppercase()
                }
                _ => return Err("named type is outside the AST projection".into()),
            };
            Ok(json!(sort))
        }
        TypeAnnotation::Tuple { items, .. } => tuple(items.iter().map(annotation)),
        _ => Err("type annotation is outside the AST projection".into()),
    }
}

fn block(block: &Block, source: &str) -> Projection<Value> {
    let mut tail = block
        .tail_expression
        .as_ref()
        .map(|expr| expression(expr, source))
        .transpose()?;
    for statement in block.statements.iter().rev() {
        tail = Some(project_statement(&statement.node, tail, source)?);
    }
    tail.ok_or_else(|| "empty block is outside the AST projection".into())
}

fn project_statement(
    statement: &Statement,
    tail: Option<Value>,
    source: &str,
) -> Projection<Value> {
    match statement {
        Statement::Expression(expr) => {
            if let Expr::Yield { abis } = &expr.node {
                let abis = abis.iter().rev().fold(None, |rest, abi| {
                    let abi = identifier(abi.as_str());
                    Some(match rest {
                        None => abi,
                        Some(rest) => json!({"More": {"abi": abi, "rest": rest}}),
                    })
                });
                return Ok(match (abis, tail) {
                    (None, Some(next)) => json!({"BareYieldThen": {"next": next}}),
                    (None, None) => json!({"$ctor": {"starstream_syntax::Block::BareYield": []}}),
                    (Some(abis), Some(next)) => {
                        json!({"AbiYieldThen": {"abis": abis, "next": next}})
                    }
                    (Some(abis), None) => json!({"AbiYield": {"abis": abis}}),
                });
            }
            let value = expression(expr, source)?;
            Ok(match tail {
                Some(next) => json!({"Discard": {"value": value, "next": next}}),
                None => json!({"DiscardLast": {"value": value}}),
            })
        }
        Statement::Return(result) => {
            let result = result
                .as_ref()
                .map(|expr| expression(expr, source))
                .transpose()?;
            Ok(match (result, tail) {
                (Some(value), Some(rest)) => json!({"ReturnThen": {"value": value, "rest": rest}}),
                (Some(value), None) => json!({"Return": {"value": value}}),
                (None, Some(rest)) => json!({"ReturnUnitThen": {"rest": rest}}),
                (None, None) => json!("ReturnUnit"),
            })
        }
        Statement::Assignment { target, value } => {
            let name = identifier(target.as_str());
            let value = expression(value, source)?;
            Ok(match tail {
                Some(next) => json!({"Assignment": {"name": name, "value": value, "next": next}}),
                None => json!({"AssignLast": {"name": name, "value": value}}),
            })
        }
        Statement::Resume { .. } if tail.is_none() => {
            Ok(json!({"$ctor": {"starstream_syntax::Block::Resume": []}}))
        }
        Statement::VariableDeclaration {
            public: false,
            mutable,
            pattern,
            ty,
            value,
            else_branch,
        } => binding(
            pattern,
            *mutable,
            ty.as_ref(),
            value,
            else_branch.as_ref(),
            tail,
            source,
        ),
        _ => Err("statement is outside the AST projection".into()),
    }
}

fn binding(
    pattern: &Pattern,
    mutable: bool,
    ty: Option<&TypeAnnotation>,
    value: &Spanned<Expr>,
    else_branch: Option<&Block>,
    tail: Option<Value>,
    source: &str,
) -> Projection<Value> {
    let next = tail.ok_or("terminal bindings are outside the AST projection")?;
    let mut fields = json!({"value": expression(value, source)?, "next": next});
    if let Some(ty) = ty {
        fields["ty"] = annotation(ty)?;
    }
    let constructor = match (pattern, else_branch) {
        (Pattern::Name(name), None) if name.len() == 1 => {
            fields["name"] = identifier(name[0].as_str());
            match (mutable, ty.is_some()) {
                (false, false) => "Let",
                (true, false) => "LetMutable",
                (false, true) => "LetTyped",
                (true, true) => "LetMutableTyped",
            }
        }
        (Pattern::AnonTuple { .. }, None) if ty.is_none() => {
            fields["pattern"] = project_pattern(pattern)?;
            if mutable {
                "LetMutableProduct"
            } else {
                "LetProduct"
            }
        }
        (Pattern::Literal { .. }, Some(fallback)) if !mutable => {
            fields["pattern"] = project_pattern(pattern)?;
            fields["fallback"] = block(fallback, source)?;
            if ty.is_some() {
                "LetElseTyped"
            } else {
                "LetElse"
            }
        }
        _ => return Err("binding pattern is outside the AST projection".into()),
    };
    Ok(json!({constructor: fields}))
}

fn project_pattern(pattern: &Pattern) -> Projection<Value> {
    match pattern {
        Pattern::Name(name) if name.len() == 1 => Ok(identifier(name[0].as_str())),
        Pattern::Wildcard { .. } => Ok(token("Id", "_")),
        Pattern::Literal { value, .. } => literal(value),
        Pattern::AnonTuple { fields, .. } => tuple(fields.iter().map(project_pattern)),
        _ => Err("pattern is outside the AST projection".into()),
    }
}

fn tuple(items: impl Iterator<Item = Projection<Value>>) -> Projection<Value> {
    let mut items = items.collect::<Result<Vec<_>, _>>()?.into_iter();
    let first = items.next().ok_or("missing first tuple element")?;
    let last = items.next_back().ok_or("missing second tuple element")?;
    let rest = items.rev().fold(
        last,
        |rest, element| json!({"More": {"element": element, "rest": rest}}),
    );
    Ok(json!({"Tuple": {"first": first, "rest": rest}}))
}

fn identifier(name: &str) -> Value {
    token(if name == "main" { "MainKeyword" } else { "Id" }, name)
}

fn token(sort: &str, text: impl serde::Serialize) -> Value {
    json!({"$token": {"sort": sort, "text": text}})
}

fn literal(literal: &Literal) -> Projection<Value> {
    match literal {
        Literal::Boolean(value) => Ok(json!(value)),
        Literal::Integer(value) => integer(value, false),
        Literal::Unit => Ok(json!({"Unit": []})),
    }
}

fn integer(literal: &IntegerLiteral, negate: bool) -> Projection<Value> {
    if literal.radix != IntegerRadix::Decimal {
        let sign = if negate { "-" } else { "" };
        return Ok(token("RadixInteger", format!("{sign}{literal}")));
    }
    let value = literal.value().ok_or("integer literal is out of range")?;
    if negate && value == 0 {
        return Ok(token("NegativeZero", format!("-{}", literal.digits)));
    }
    Ok(serde_json::to_value(if negate { -value } else { value })?)
}

fn expression(expr: &Spanned<Expr>, source: &str) -> Projection<Value> {
    match &expr.node {
        Expr::Runtime { callee, args } if args.is_empty() => {
            let Expr::ScopedName(name) = &callee.node else {
                return Err("runtime callee is outside the AST projection".into());
            };
            if name.len() != 1 {
                return Err("qualified runtime callee is outside the AST projection".into());
            }
            Ok(json!({"RuntimeCall": {"name": identifier(name[0].as_str())}}))
        }
        Expr::Call { callee, args } if args.is_empty() => {
            let Expr::ScopedName(name) = &callee.node else {
                return Err("script callee is outside the AST projection".into());
            };
            if name.len() != 1 {
                return Err("qualified script callee is outside the AST projection".into());
            }
            Ok(json!({"CallNoArguments": {"name": identifier(name[0].as_str())}}))
        }
        Expr::Literal(value) => literal(value),
        Expr::Disclose { expr } => Ok(json!({"Disclose": {"operand": expression(expr, source)?}})),
        Expr::ScopedName(name) if name.len() == 1 => Ok(identifier(name[0].as_str())),
        Expr::Unary {
            op: UnaryOp::Negate,
            expr: operand,
        } => {
            // The native parser keeps a unary operator. KRS combines it with
            // an adjacent numeral in the lexer and otherwise retains Negate.
            if let Expr::Literal(Literal::Integer(value)) = &operand.node
                && source.as_bytes().get(operand.span.start.wrapping_sub(1)) == Some(&b'-')
            {
                return integer(value, true);
            }
            Ok(json!({"Negate": {"operand": expression(operand, source)?}}))
        }
        Expr::Grouping(value) => Ok(json!({"Parentheses": {"value": expression(value, source)?}})),
        Expr::Tuple(items) => tuple(items.iter().map(|item| expression(item, source))),
        Expr::Block(nested) => Ok(json!({"Nested": {"body": block(nested, source)?}})),
        Expr::Binary { op, left, right } => {
            let name = match op {
                BinaryOp::Equal => "Equal",
                BinaryOp::Add => "Add",
                BinaryOp::Subtract => "Subtract",
                BinaryOp::Multiply => "Multiply",
                BinaryOp::Divide => "Divide",
                BinaryOp::Remainder => "Remainder",
                _ => return Err("operator is outside the AST projection".into()),
            };
            Ok(json!({name: {"lhs": expression(left, source)?, "rhs": expression(right, source)?}}))
        }
        Expr::If {
            branches,
            else_branch: Some(otherwise),
        } => {
            let mut rest = json!({"Else": {"body": block(otherwise, source)?}});
            for (index, (condition, yes)) in branches.iter().enumerate().rev() {
                let IfCondition::Bool(condition) = condition else {
                    return Err(
                        "only Boolean conditions are supported by the AST projection".into(),
                    );
                };
                let name = if index == 0 { "Conditional" } else { "ElseIf" };
                rest = json!({name: {
                    "condition": expression(condition, source)?,
                    "yes": block(yes, source)?,
                    "rest": rest,
                }});
            }
            Ok(rest)
        }
        Expr::Match { scrutinee, arms } => {
            let mut list = None;
            for arm in arms.iter().rev() {
                let arm = json!({"Arm": {"pattern": project_pattern(&arm.pattern)?, "body": block(&arm.body, source)?}});
                list = Some(match list {
                    Some(rest) => json!({"More": {"arm": arm, "rest": rest}}),
                    None => json!({"Trailing": {"arm": arm}}),
                });
            }
            let arms = list.ok_or("empty matches are outside the AST projection")?;
            Ok(json!({"Match": {"value": expression(scrutinee, source)?, "arms": arms}}))
        }
        _ => Err("expression is outside the AST projection".into()),
    }
}
