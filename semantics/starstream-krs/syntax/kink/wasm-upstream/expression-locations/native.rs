use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, module_graph::ModuleContents};
use starstream_types::{
    Block, Definition, Expr, FileSystem, FunctionExport, Identifier, IfCondition, Literal, Program,
    Span, Spanned, Statement, TokenPart, UtxoPart,
};
use std::{error::Error, ffi::OsStr, path::Path};

fn token_bodies(
    program: &Program,
    mut observe_body: impl FnMut(Value, &Block) -> Value,
) -> Vec<Value> {
    let mut owners = Vec::new();
    let tokens = program
        .definitions
        .iter()
        .filter_map(|definition| match &definition.node {
            Definition::Token(token) => Some(token),
            _ => None,
        });
    for (token_ordinal, token) in tokens.enumerate() {
        for (member_ordinal, part) in token.parts.iter().enumerate() {
            let owner = |kind| {
                json!({
                    "kind": kind,
                    "token": token.name.name,
                    "tokenOrdinal": token_ordinal,
                    "memberOrdinal": member_ordinal,
                })
            };
            match part {
                TokenPart::Function(function) => {
                    let kind = match function.export {
                        Some(FunctionExport::TokenMint) => "token-mint",
                        Some(FunctionExport::TokenBurn) => "token-burn",
                        _ => "token-private-method",
                    };
                    let mut owner = owner(kind);
                    owner["name"] = json!(function.name.name);
                    owners.push(observe_body(owner, &function.body));
                }
                TokenPart::AbiImpl { abi, parts } => {
                    for (method_ordinal, method) in parts.iter().enumerate() {
                        let mut owner = owner("token-abi-method");
                        owner["name"] = json!(method.name.name);
                        owner["abi"] = json!(abi.name);
                        owner["methodOrdinal"] = json!(method_ordinal);
                        owners.push(observe_body(owner, &method.body));
                    }
                }
                TokenPart::Storage(_) => {}
            }
        }
    }
    owners
}

fn range(span: Span) -> [usize; 2] {
    [span.start, span.end]
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Selection {
    Atoms,
    Qualified,
    Compound,
    DirectFields,
}

fn qualified_components(expression: &Spanned<Expr>) -> Option<(&'static str, &[Identifier])> {
    fn names(callee: &Spanned<Expr>) -> Option<&[Identifier]> {
        match &callee.node {
            Expr::ScopedName(parts) if parts.len() > 1 => Some(parts),
            _ => None,
        }
    }

    match &expression.node {
        Expr::ScopedName(parts) if parts.len() > 1 => Some(("read", parts)),
        Expr::Call { callee, .. } => names(callee).map(|parts| ("call", parts)),
        Expr::Runtime { callee, .. } => names(callee).map(|parts| ("runtime", parts)),
        Expr::Raise { callee, .. } => names(callee).map(|parts| ("raise", parts)),
        Expr::Emit { callee, .. } => names(callee).map(|parts| ("emit", parts)),
        Expr::StructConstructor { name, .. } if name.len() > 1 => Some(("record", name)),
        _ => None,
    }
}

fn compound_expression(expression: &Spanned<Expr>, observations: &mut Vec<Value>) {
    let (kind, operator) = match &expression.node {
        Expr::Binary { op, .. } => ("binary", Some(op.as_str())),
        Expr::Unary { op, .. } => ("unary", Some(op.as_str())),
        Expr::Call { callee, .. } if matches!(callee.node, Expr::FieldAccess { .. }) => {
            ("method-call", None)
        }
        Expr::Call { .. } => ("call", None),
        Expr::FieldAccess { .. } => ("field-access", None),
        Expr::Runtime { .. } => ("runtime", None),
        Expr::Raise { .. } => ("raise", None),
        Expr::Emit { .. } => ("emit", None),
        Expr::Disclose { .. } => ("disclose", None),
        Expr::Grouping(_) => ("grouping", None),
        Expr::Tuple(_) => ("tuple", None),
        Expr::StructConstructor { .. } => ("record", None),
        Expr::Block(_) => ("block", None),
        Expr::If { .. } => ("if", None),
        Expr::Match { .. } => ("match", None),
        Expr::Yield { .. } => ("yield", None),
        Expr::ScopedName(_) | Expr::Literal(_) | Expr::Error => return,
    };
    observations
        .push(json!({ "kind": kind, "operator": operator, "range": range(expression.span) }));
}

fn identifier(kind: &str, identifier: &Identifier, observations: &mut Vec<Value>) {
    observations.push(json!({
        "kind": kind, "spelling": identifier.name, "range": range(identifier.span),
    }));
}

fn direct_fields(expression: &Spanned<Expr>, observations: &mut Vec<Value>) {
    match &expression.node {
        Expr::Call { callee, .. }
        | Expr::Emit { callee, .. }
        | Expr::Raise { callee, .. }
        | Expr::Runtime { callee, .. } => match &callee.node {
            Expr::ScopedName(parts) if parts.len() == 1 => {
                identifier("bare-callee", &parts[0], observations);
            }
            Expr::FieldAccess { field, .. } => identifier("method-member", field, observations),
            _ => {}
        },
        Expr::FieldAccess { field, .. } => identifier("field-member", field, observations),
        Expr::Yield { abis } => {
            for abi in abis {
                identifier("yield-abi", abi, observations);
            }
        }
        Expr::Error => observations.push(json!({
            "kind": "error", "spelling": "error", "range": range(expression.span),
        })),
        _ => {}
    }
}

fn expression(expression: &Spanned<Expr>, selection: Selection, leaves: &mut Vec<Value>) {
    if selection == Selection::Compound {
        compound_expression(expression, leaves);
    }
    if selection == Selection::DirectFields {
        direct_fields(expression, leaves);
    }
    if selection == Selection::Qualified {
        if let Some((kind, identifiers)) = qualified_components(expression) {
            let components: Vec<_> = identifiers
                .iter()
                .map(
                    |identifier| json!({"spelling":identifier.name,"range":range(identifier.span)}),
                )
                .collect();
            leaves.push(
                json!({"kind":kind,"components":components,"expression":range(expression.span)}),
            );
        }
    }
    match &expression.node {
        Expr::ScopedName(parts) if parts.len() == 1 && selection == Selection::Atoms => {
            let identifier = &parts[0];
            leaves.push(json!({"kind":"name","value":identifier.name,"range":range(identifier.span),"expression":range(expression.span)}));
        }
        Expr::Literal(Literal::Integer(integer)) if selection == Selection::Atoms => {
            leaves.push(json!({"kind":"integer","value":integer.to_string(),"range":range(expression.span),"expression":range(expression.span)}));
        }
        Expr::Literal(Literal::Boolean(boolean)) if selection == Selection::Atoms => {
            leaves.push(json!({"kind":"boolean","value":boolean,"range":range(expression.span),"expression":range(expression.span)}));
        }
        Expr::Grouping(inner)
        | Expr::Unary { expr: inner, .. }
        | Expr::Disclose { expr: inner } => {
            self::expression(inner, selection, leaves);
        }
        Expr::Tuple(elements) => {
            for element in elements {
                self::expression(element, selection, leaves);
            }
        }
        Expr::StructConstructor { fields, .. } => {
            for field in fields {
                self::expression(&field.value, selection, leaves);
            }
        }
        Expr::Block(body) => block(body, selection, leaves),
        Expr::Match { scrutinee, arms } => {
            self::expression(scrutinee, selection, leaves);
            for arm in arms {
                block(&arm.body, selection, leaves);
            }
        }
        Expr::Binary { left, right, .. } => {
            self::expression(left, selection, leaves);
            self::expression(right, selection, leaves);
        }
        Expr::FieldAccess { target, .. } => self::expression(target, selection, leaves),
        Expr::Call { callee, args } => {
            if selection == Selection::Compound
                && let Expr::FieldAccess { target, .. } = &callee.node
            {
                leaves.push(json!({
                    "kind":"method-head", "operator": null, "range":range(callee.span),
                }));
                self::expression(target, selection, leaves);
            } else if selection == Selection::DirectFields
                && let Expr::FieldAccess { target, .. } = &callee.node
            {
                self::expression(target, selection, leaves);
            } else if !matches!(callee.node, Expr::ScopedName(_)) {
                self::expression(callee, selection, leaves);
            }
            for argument in args {
                self::expression(argument, selection, leaves);
            }
        }
        Expr::Emit { args, .. } | Expr::Raise { args, .. } | Expr::Runtime { args, .. } => {
            for argument in args {
                self::expression(argument, selection, leaves);
            }
        }
        Expr::ScopedName(_) | Expr::Literal(_) | Expr::Yield { .. } | Expr::Error => {}
        Expr::If {
            branches,
            else_branch,
        } => {
            for (condition, branch) in branches {
                match condition {
                    IfCondition::Bool(test) => self::expression(test, selection, leaves),
                    IfCondition::Is { name, abi_name } if selection == Selection::DirectFields => {
                        identifier("if-is-subject", name, leaves);
                        identifier("if-is-abi", abi_name, leaves);
                    }
                    IfCondition::Is { .. } => {}
                }
                block(branch, selection, leaves);
            }
            if let Some(branch) = else_branch {
                block(branch, selection, leaves);
            }
        }
    }
}

fn block(body: &Block, selection: Selection, leaves: &mut Vec<Value>) {
    for statement in &body.statements {
        match &statement.node {
            Statement::VariableDeclaration {
                value, else_branch, ..
            } => {
                expression(value, selection, leaves);
                if let Some(branch) = else_branch {
                    block(branch, selection, leaves);
                }
            }
            Statement::Assignment { value, .. }
            | Statement::Expression(value)
            | Statement::Return(Some(value)) => expression(value, selection, leaves),
            Statement::Return(None) | Statement::Resume { .. } => {}
            Statement::TryWith { subject, effects } => {
                block(subject, selection, leaves);
                for handler in effects {
                    block(&handler.body, selection, leaves);
                }
            }
            Statement::While { condition, body } => {
                expression(condition, selection, leaves);
                block(body, selection, leaves);
            }
        }
    }
    if let Some(tail) = &body.tail_expression {
        expression(tail, selection, leaves);
    }
}

fn body(owner: Value, block_body: &Block, selection: Selection) -> Value {
    let mut leaves = Vec::new();
    block(block_body, selection, &mut leaves);
    json!({ "owner": owner, "leaves": leaves })
}

fn test_and_utxo_bodies(program: &Program, selection: Selection) -> Vec<Value> {
    let mut owners = Vec::new();
    let mut test_ordinal = 0;
    let mut utxo_ordinal = 0;
    for definition in &program.definitions {
        match &definition.node {
            Definition::Test(test) => {
                let description = test.description.as_ref().map(|string| &string.value);
                owners.push(body(
                    json!({
                        "kind": "test", "ordinal": test_ordinal, "description": description,
                    }),
                    &test.body,
                    selection,
                ));
                test_ordinal += 1;
            }
            Definition::Utxo(utxo) => {
                for (ordinal, part) in utxo.parts.iter().enumerate() {
                    let owner = |kind| {
                        json!({
                            "kind": kind, "utxo": utxo.name.name, "utxoOrdinal": utxo_ordinal,
                            "memberOrdinal": ordinal,
                        })
                    };
                    match part {
                        UtxoPart::Function(function) => {
                            let kind = match function.export {
                                Some(FunctionExport::UtxoMain) => "utxo-constructor",
                                Some(FunctionExport::UtxoPublic) => "utxo-public-method",
                                _ => "utxo-private-method",
                            };
                            let mut owner = owner(kind);
                            owner["name"] = json!(function.name.name);
                            owners.push(body(owner, &function.body, selection));
                        }
                        UtxoPart::AbiImpl { abi, parts } => {
                            for (index, method) in parts.iter().enumerate() {
                                let mut owner = owner("utxo-abi-method");
                                owner["name"] = json!(method.name.name);
                                owner["abi"] = json!(abi.name);
                                owner["methodOrdinal"] = json!(index);
                                owners.push(body(owner, &method.body, selection));
                            }
                        }
                        UtxoPart::Storage(_) => {}
                    }
                }
                utxo_ordinal += 1;
            }
            _ => {}
        }
    }
    owners
}

fn main() -> Result<(), Box<dyn Error>> {
    let mut args = std::env::args_os().skip(1).peekable();
    let scope = args.next_if(|arg| {
        arg == "--members"
            || arg == "--top-level-and-members"
            || arg == "--qualified-expression-paths"
            || arg == "--token-bodies"
            || arg == "--compound-expression-envelopes"
            || arg == "--direct-expression-fields"
    });
    let selection = match scope.as_deref().and_then(OsStr::to_str) {
        Some("--qualified-expression-paths") => Selection::Qualified,
        Some("--compound-expression-envelopes") => Selection::Compound,
        Some("--direct-expression-fields") => Selection::DirectFields,
        _ => Selection::Atoms,
    };
    for path in args {
        let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), Path::new(&path))
            .map_err(|errors| format!("Expected native source AST: {errors:?}"))?;
        let ModuleContents::Starstream(program) = &graph.module(entry).contents else {
            return Err("Expected Starstream source module".into());
        };
        let scope = scope.as_deref();
        if scope == Some(OsStr::new("--token-bodies")) {
            let owners = token_bodies(program, |owner, block| body(owner, block, selection));
            println!("{}", json!({"source":path.to_str(),"declarations":owners}));
            continue;
        }
        let mut owners = if scope == Some(OsStr::new("--members")) {
            Vec::new()
        } else {
            program
                .definitions
                .iter()
                .filter_map(|definition| {
                    let Definition::Function(function) = &definition.node else {
                        return None;
                    };
                    Some(body(json!(function.name.name), &function.body, selection))
                })
                .collect()
        };
        if scope.is_some() {
            owners.extend(test_and_utxo_bodies(program, selection));
            if matches!(selection, Selection::Compound | Selection::DirectFields) {
                owners.extend(token_bodies(program, |owner, block| {
                    body(owner, block, selection)
                }));
            }
        }
        println!("{}", json!({"source":path.to_str(),"declarations":owners}));
    }
    Ok(())
}
