//! Observe the native tree walker on the corpus's typed integer and local-binding inputs.

use std::{error::Error, io, ops::ControlFlow};

use serde::Deserialize;
use serde_json::json;
use starstream_interpreter::{Locals, Value, eval};
use starstream_types::{
    BinaryOp, Identifier, IntWidth, Literal, Spanned, Type, TypedBlock, TypedExpr, TypedExprKind,
    TypedPattern, TypedStatement,
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

#[derive(Deserialize)]
struct Request {
    protocol: String,
    inputs: Inputs,
}

#[derive(Deserialize)]
struct Inputs {
    program: Program,
    invocations: Vec<Invocation>,
}

#[derive(Deserialize)]
enum Program {
    Definitions { definitions: Vec<Definition> },
}

#[derive(Deserialize)]
enum Definition {
    Script {
        name: String,
        parameters: Vec<Parameter>,
        result: Scalar,
        body: Body,
    },
}

#[derive(Deserialize)]
enum Parameter {
    Parameter {
        slot: usize,
        #[serde(rename = "ty")]
        _ty: IntegerType,
    },
}

#[derive(Deserialize)]
enum Invocation {
    CallScript { name: String, arguments: Vec<i64> },
}

#[derive(Clone, Copy, Deserialize)]
enum Scalar {
    Unit,
    #[serde(untagged)]
    Integer(IntegerType),
}

impl Scalar {
    fn native_type(self) -> Type {
        match self {
            Self::Unit => Type::unit(),
            Self::Integer(width) => Type::Int(width.native()),
        }
    }
}

#[derive(Clone, Copy, Deserialize)]
enum IntegerType {
    I8,
    I64,
    U8,
}

impl IntegerType {
    fn native(self) -> IntWidth {
        match self {
            Self::I8 => IntWidth::I8,
            Self::I64 => IntWidth::I64,
            Self::U8 => IntWidth::U8,
        }
    }

    fn spelling(self) -> &'static str {
        match self {
            Self::I8 => "i8",
            Self::I64 => "i64",
            Self::U8 => "u8",
        }
    }
}

#[derive(Deserialize)]
enum Expression {
    Unit,
    Integer {
        value: i64,
        ty: IntegerType,
    },
    Argument {
        slot: usize,
        ty: IntegerType,
    },
    Local {
        slot: usize,
        ty: IntegerType,
    },
    Binary {
        op: Operator,
        ty: IntegerType,
        left: Box<Expression>,
        right: Box<Expression>,
    },
}

#[derive(Deserialize)]
enum Operator {
    Add,
    Multiply,
    Divide,
    Remainder,
    #[cfg(feature = "bitwise")]
    BitAnd,
    #[cfg(feature = "bitwise")]
    BitXor,
    #[cfg(feature = "bitwise")]
    BitOr,
    #[cfg(feature = "bitwise")]
    ShiftLeft,
    #[cfg(feature = "bitwise")]
    ShiftRight,
}

impl Operator {
    fn native(&self) -> BinaryOp {
        match self {
            Self::Add => BinaryOp::Add,
            Self::Multiply => BinaryOp::Multiply,
            Self::Divide => BinaryOp::Divide,
            Self::Remainder => BinaryOp::Remainder,
            #[cfg(feature = "bitwise")]
            Self::BitAnd => BinaryOp::BitAnd,
            #[cfg(feature = "bitwise")]
            Self::BitXor => BinaryOp::BitXor,
            #[cfg(feature = "bitwise")]
            Self::BitOr => BinaryOp::BitOr,
            #[cfg(feature = "bitwise")]
            Self::ShiftLeft => BinaryOp::ShiftLeft,
            #[cfg(feature = "bitwise")]
            Self::ShiftRight => BinaryOp::ShiftRight,
        }
    }
}

#[derive(Deserialize)]
enum Body {
    Tail {
        value: Expression,
    },
    Let {
        slot: usize,
        #[serde(rename = "ty")]
        _ty: IntegerType,
        mutable: bool,
        value: Expression,
        next: Box<Body>,
    },
    Assign {
        slot: usize,
        value: Expression,
        next: Box<Body>,
    },
}

fn local(slot: usize) -> Identifier {
    Identifier::anon(format!("slot{slot}"))
}

impl Expression {
    fn native(&self, arguments: &[i64]) -> Result<Spanned<TypedExpr>> {
        let width_and_kind = match self {
            Self::Unit => {
                return Ok(Spanned::none(TypedExpr::new(
                    Type::unit(),
                    TypedExprKind::Literal(Literal::Unit),
                )));
            }
            Self::Integer { value, ty } => (
                *ty,
                TypedExprKind::Literal(Literal::Integer(i128::from(*value).into())),
            ),
            Self::Argument { slot, ty } => {
                let value = *arguments.get(*slot).ok_or("invalid argument slot")?;
                (
                    *ty,
                    TypedExprKind::Literal(Literal::Integer(i128::from(value).into())),
                )
            }
            Self::Local { slot, ty } => (*ty, TypedExprKind::from(local(*slot))),
            Self::Binary {
                op,
                ty,
                left,
                right,
            } => (
                *ty,
                TypedExprKind::Binary {
                    op: op.native(),
                    left: Box::new(left.native(arguments)?),
                    right: Box::new(right.native(arguments)?),
                },
            ),
        };
        let (width, kind) = width_and_kind;
        Ok(Spanned::none(TypedExpr::new(
            Type::Int(width.native()),
            kind,
        )))
    }
}

impl Body {
    fn native(&self, arguments: &[i64]) -> Result<TypedBlock> {
        let mut statements = Vec::new();
        let mut body = self;
        loop {
            match body {
                Self::Tail { value } => {
                    return Ok(TypedBlock {
                        statements,
                        tail_expression: Some(value.native(arguments)?),
                    });
                }
                Self::Let {
                    slot,
                    _ty: _,
                    mutable,
                    value,
                    next,
                } => {
                    statements.push(TypedStatement::VariableDeclaration {
                        public: false,
                        mutable: *mutable,
                        pattern: TypedPattern::Binding(local(*slot)),
                        value: value.native(arguments)?,
                        else_branch: None,
                    });
                    body = next;
                }
                Self::Assign { slot, value, next } => {
                    statements.push(TypedStatement::Assignment {
                        target: local(*slot),
                        value: value.native(arguments)?,
                    });
                    body = next;
                }
            }
        }
    }
}

fn observe(request: Request) -> Result<Vec<String>> {
    if request.protocol != "kink-implementation/6" {
        return Err("unsupported KINK protocol".into());
    }
    let Program::Definitions { definitions } = request.inputs.program;
    request
        .inputs
        .invocations
        .iter()
        .map(|Invocation::CallScript { name, arguments }| {
            let Some(Definition::Script {
                parameters,
                result,
                body,
                ..
            }) = definitions
                .iter()
                .find(|Definition::Script { name: declared, .. }| declared == name)
            else {
                return Err(format!("unknown script {name}").into());
            };
            if parameters.len() != arguments.len()
                || parameters
                    .iter()
                    .enumerate()
                    .any(|(index, Parameter::Parameter { slot, .. })| index != *slot)
            {
                return Err(format!("unexpected argument layout for {name}").into());
            }
            let expression = match body {
                Body::Tail { value } => value.native(arguments)?.node,
                _ => TypedExpr::new(
                    result.native_type(),
                    TypedExprKind::Block(Box::new(body.native(arguments)?)),
                ),
            };
            match (result, eval(&expression, &Locals::default())) {
                (Scalar::Integer(width), ControlFlow::Continue(Value::Number(number))) => {
                    Ok(format!("script:{name}:{}:{number}", width.spelling()))
                }
                (Scalar::Unit, ControlFlow::Continue(Value::Unit)) => {
                    Ok(format!("script:{name}:unit"))
                }
                _ => Err(format!("unexpected native result for {name}").into()),
            }
        })
        .collect()
}

fn main() {
    if std::env::args().nth(1).as_deref() == Some("--reference") {
        println!(
            "{}",
            option_env!("STARSTREAM_NATIVE_INTERPRETER_REVISION").unwrap_or("")
        );
        return;
    }
    let answer = match serde_json::from_reader::<_, Request>(io::stdin().lock())
        .map_err(|error| Box::new(error) as Box<dyn Error>)
        .and_then(observe)
    {
        Ok(observations) => json!({
            "end": "final", "cells": { "outcome": "completed", "reason": "", "observations": observations }, "readings": [],
        }),
        Err(error) => {
            json!({ "end": "could-not-apply", "reason": error.to_string(), "readings": [] })
        }
    };
    println!("{answer}");
}
