//! Tree-walking interpreter for the Starstream DSL.

use std::ops::{Add, ControlFlow, Div, Mul, Neg, Not, Rem, Sub};
use std::{cell::Cell, collections::BTreeMap, rc::Rc};

use starstream_types::{
    BinaryOp, Literal, Type, TypedBlock, TypedDefinition, TypedExpr, TypedExprKind,
    TypedFunctionDef, TypedIfCondition, TypedPattern, TypedProgram, TypedStatement, UnaryOp,
};

#[cfg(test)]
use starstream_types::{IntegerLiteral, Spanned};

// ----------------------------------------------------------------------------
// Tree walker

/// Execute a program.
pub fn exec_program(program: &TypedProgram) {
    if let Some(function) = program
        .definitions
        .iter()
        .find_map(|definition| match definition {
            TypedDefinition::Function(function) => Some(function),
            _ => None,
        })
    {
        eval_function(function);
    }
}

fn eval_function(function: &TypedFunctionDef) {
    let _ = eval_block(&function.body, &Default::default());
}

fn eval_block(block: &TypedBlock, locals: &Locals) -> ControlFlow<Value, Value> {
    let mut locals = locals.clone();
    for statement in &block.statements {
        match statement {
            TypedStatement::VariableDeclaration {
                public: _,
                mutable: _,
                pattern,
                value,
                else_branch,
            } => {
                let value = eval(&value.node, &locals)?;
                if let Some(bindings) = match_pattern(pattern, &value) {
                    for (name, value) in bindings {
                        locals.vars.insert(name, Rc::new(Cell::new(value)));
                    }
                } else if let Some(else_branch) = else_branch {
                    let _ = eval_block(else_branch, &locals)?;
                    unreachable!("type checker requires a diverging `let ... else` block");
                } else {
                    unreachable!("type checker requires a plain `let` pattern to be irrefutable");
                }
            }
            TypedStatement::Assignment { target, value } => {
                let value = eval(&value.node, &locals)?;
                locals.set(&target.name, value);
            }
            TypedStatement::Expression(expr) => {
                let _: Value = eval(&expr.node, &locals)?;
            }
            TypedStatement::While { condition, body } => {
                while eval(&condition.node, &locals)?.to_bool() {
                    let _: Value = eval_block(body, &locals)?;
                }
            }
            TypedStatement::Return(Some(expr)) => {
                return ControlFlow::Break(eval(&expr.node, &locals)?);
            }
            TypedStatement::Return(None) => {
                return ControlFlow::Break(Value::Unit);
            }
            TypedStatement::Resume => {
                return ControlFlow::Break(Value::Unit);
            }
            TypedStatement::TryWith { .. } => todo!(),
        }
    }

    if let Some(expr) = &block.tail_expression {
        ControlFlow::Continue(eval(&expr.node, &locals)?)
    } else {
        ControlFlow::Continue(Value::Unit)
    }
}

fn match_pattern(pattern: &TypedPattern, value: &Value) -> Option<Vec<(String, Value)>> {
    match pattern {
        TypedPattern::Binding(name) => Some(vec![(name.name.clone(), *value)]),
        TypedPattern::Wildcard => Some(Vec::new()),
        TypedPattern::Literal(Literal::Integer(integer)) => {
            (*value == Value::Number(integer.value()? as i64)).then(Vec::new)
        }
        TypedPattern::Literal(Literal::Boolean(boolean)) => {
            (*value == Value::Boolean(*boolean)).then(Vec::new)
        }
        TypedPattern::Literal(Literal::Unit) => (*value == Value::Unit).then(Vec::new),
        TypedPattern::Struct { .. }
        | TypedPattern::Tuple { .. }
        | TypedPattern::AnonTuple { .. }
        | TypedPattern::Constant { .. } => {
            todo!("compound pattern values are not yet supported by the interpreter")
        }
    }
}

/// Evaluate an expression.
pub fn eval(expr: &TypedExpr, locals: &Locals) -> ControlFlow<Value, Value> {
    ControlFlow::Continue(match &expr.kind {
        // Identifiers
        TypedExprKind::ScopedName { name, .. } => locals.get(name.last().unwrap().as_str()),
        // Literals
        // Overflowing digits are rejected by the type checker before evaluation.
        TypedExprKind::Literal(Literal::Integer(i)) => Value::Number(i.value().unwrap_or(0) as i64),
        TypedExprKind::Literal(Literal::Boolean(b)) => Value::Boolean(*b),
        TypedExprKind::Literal(Literal::Unit) => Value::Unit,
        // Arithmetic operators
        TypedExprKind::Binary {
            op: BinaryOp::Add,
            left,
            right,
        } => eval(&left.node, locals)? + eval(&right.node, locals)?,
        TypedExprKind::Binary {
            op: BinaryOp::Subtract,
            left,
            right,
        } => eval(&left.node, locals)? - eval(&right.node, locals)?,
        TypedExprKind::Binary {
            op: BinaryOp::Multiply,
            left,
            right,
        } => eval(&left.node, locals)? * eval(&right.node, locals)?,
        TypedExprKind::Binary {
            op: BinaryOp::Divide,
            left,
            right,
        } => eval(&left.node, locals)? / eval(&right.node, locals)?,
        TypedExprKind::Binary {
            op: BinaryOp::Remainder,
            left,
            right,
        } => eval(&left.node, locals)? % eval(&right.node, locals)?,
        TypedExprKind::Unary {
            op: UnaryOp::Negate,
            expr,
        } => -eval(&expr.node, locals)?,
        TypedExprKind::Unary {
            op: UnaryOp::Not,
            expr,
        } => !eval(&expr.node, locals)?,
        TypedExprKind::Binary {
            op: BinaryOp::BitAnd,
            left,
            right,
        } => {
            let (Value::Number(lhs), Value::Number(rhs)) =
                (eval(&left.node, locals)?, eval(&right.node, locals)?)
            else {
                panic!("bad: & operands");
            };
            Value::Number(lhs & rhs)
        }
        TypedExprKind::Binary {
            op: BinaryOp::BitXor,
            left,
            right,
        } => {
            let (Value::Number(lhs), Value::Number(rhs)) =
                (eval(&left.node, locals)?, eval(&right.node, locals)?)
            else {
                panic!("bad: ^ operands");
            };
            Value::Number(lhs ^ rhs)
        }
        TypedExprKind::Binary {
            op: BinaryOp::BitOr,
            left,
            right,
        } => {
            let (Value::Number(lhs), Value::Number(rhs)) =
                (eval(&left.node, locals)?, eval(&right.node, locals)?)
            else {
                panic!("bad: | operands");
            };
            Value::Number(lhs | rhs)
        }
        TypedExprKind::Binary {
            op: BinaryOp::ShiftLeft,
            left,
            right,
        } => {
            let (Value::Number(lhs), Value::Number(rhs)) =
                (eval(&left.node, locals)?, eval(&right.node, locals)?)
            else {
                panic!("bad: << operands");
            };
            let bits = match &left.node.ty {
                Type::Int(w) => w.bit_width() as i64,
                _ => 64,
            };
            assert!(rhs >= 0 && rhs < bits, "shift count out of range: {rhs}");
            let shifted = lhs.wrapping_shl(rhs as u32);
            let normalized = match &left.node.ty {
                Type::Int(starstream_types::IntWidth::I8) => (shifted as i8) as i64,
                Type::Int(starstream_types::IntWidth::I16) => (shifted as i16) as i64,
                Type::Int(starstream_types::IntWidth::I32) => (shifted as i32) as i64,
                Type::Int(starstream_types::IntWidth::U8) => (shifted as u8) as i64,
                Type::Int(starstream_types::IntWidth::U16) => (shifted as u16) as i64,
                Type::Int(starstream_types::IntWidth::U32) => (shifted as u32) as i64,
                _ => shifted,
            };
            Value::Number(normalized)
        }
        TypedExprKind::Binary {
            op: BinaryOp::ShiftRight,
            left,
            right,
        } => {
            let (Value::Number(lhs), Value::Number(rhs)) =
                (eval(&left.node, locals)?, eval(&right.node, locals)?)
            else {
                panic!("bad: >> operands");
            };
            let (bits, signed) = match &left.node.ty {
                Type::Int(w) => (w.bit_width() as i64, w.is_signed()),
                _ => (64, true),
            };
            assert!(rhs >= 0 && rhs < bits, "shift count out of range: {rhs}");
            let shifted = if signed {
                lhs.wrapping_shr(rhs as u32)
            } else {
                ((lhs as u64).wrapping_shr(rhs as u32)) as i64
            };
            Value::Number(shifted)
        }
        // Comparison operators
        TypedExprKind::Binary {
            op: BinaryOp::Equal,
            left,
            right,
        } => Value::from(eval(&left.node, locals)? == eval(&right.node, locals)?),
        TypedExprKind::Binary {
            op: BinaryOp::NotEqual,
            left,
            right,
        } => Value::from(eval(&left.node, locals)? != eval(&right.node, locals)?),
        TypedExprKind::Binary {
            op: BinaryOp::Less,
            left,
            right,
        } => Value::from(eval(&left.node, locals)? < eval(&right.node, locals)?),
        TypedExprKind::Binary {
            op: BinaryOp::Greater,
            left,
            right,
        } => Value::from(eval(&left.node, locals)? > eval(&right.node, locals)?),
        TypedExprKind::Binary {
            op: BinaryOp::LessEqual,
            left,
            right,
        } => Value::from(eval(&left.node, locals)? <= eval(&right.node, locals)?),
        TypedExprKind::Binary {
            op: BinaryOp::GreaterEqual,
            left,
            right,
        } => Value::from(eval(&left.node, locals)? >= eval(&right.node, locals)?),
        // Short-circuiting operators
        TypedExprKind::Binary {
            op: BinaryOp::And,
            left,
            right,
        } => {
            let left = eval(&left.node, locals)?;
            if left.to_bool() {
                eval(&right.node, locals)?
            } else {
                left
            }
        }
        TypedExprKind::Binary {
            op: BinaryOp::Or,
            left,
            right,
        } => {
            let left = eval(&left.node, locals)?;
            if left.to_bool() {
                left
            } else {
                eval(&right.node, locals)?
            }
        }
        // Nesting
        TypedExprKind::Grouping(expr) => eval(&expr.node, locals)?,
        TypedExprKind::Disclose { expr } | TypedExprKind::Upcast { expr } => {
            eval(&expr.node, locals)?
        }
        TypedExprKind::Downcast { .. } => todo!("interpreter: downcast is not yet implemented"),
        TypedExprKind::Block(block) => eval_block(block, locals)?,
        TypedExprKind::If {
            branches,
            else_branch,
        } => {
            for (condition, block) in branches {
                match condition {
                    TypedIfCondition::Bool(condition) => {
                        if eval(&condition.node, locals)?.to_bool() {
                            return eval_block(block, locals);
                        }
                    }
                    TypedIfCondition::Is { .. } => {
                        todo!("interpreter: if...is not yet implemented")
                    }
                }
            }
            if let Some(else_branch) = else_branch {
                eval_block(else_branch, locals)?
            } else {
                Value::Unit
            }
        }
        TypedExprKind::StructConstructor { .. }
        | TypedExprKind::Tuple(_)
        | TypedExprKind::FieldAccess { .. }
        | TypedExprKind::Call { .. }
        | TypedExprKind::Match { .. }
        | TypedExprKind::Emit { .. }
        | TypedExprKind::Raise { .. }
        | TypedExprKind::Runtime { .. }
        | TypedExprKind::Yield { .. } => {
            todo!("not supported in the interpreter yet")
        }
        TypedExprKind::Error => panic!("explicit error"),
    })
}

#[test]
fn eval_math() {
    assert_eq!(
        eval(
            &TypedExpr::new(
                Type::int(),
                TypedExprKind::Binary {
                    op: BinaryOp::Add,
                    left: Box::new(Spanned::none(TypedExpr::new(
                        Type::int(),
                        TypedExprKind::Literal(Literal::Integer(IntegerLiteral::from(17)))
                    ))),
                    right: Box::new(Spanned::none(TypedExpr::new(
                        Type::int(),
                        TypedExprKind::Literal(Literal::Integer(IntegerLiteral::from(33)))
                    ))),
                },
            ),
            &Default::default()
        ),
        ControlFlow::Continue(Value::Number(50))
    );
}

#[test]
fn eval_bitwise() {
    use starstream_types::IntWidth;
    let bin = |ty: Type, op: BinaryOp, lhs: i128, rhs: i128| {
        eval(
            &TypedExpr::new(
                ty.clone(),
                TypedExprKind::Binary {
                    op,
                    left: Box::new(Spanned::none(TypedExpr::new(
                        ty.clone(),
                        TypedExprKind::Literal(Literal::Integer(IntegerLiteral::from(lhs))),
                    ))),
                    right: Box::new(Spanned::none(TypedExpr::new(
                        ty,
                        TypedExprKind::Literal(Literal::Integer(IntegerLiteral::from(rhs))),
                    ))),
                },
            ),
            &Default::default(),
        )
    };

    assert_eq!(
        bin(Type::Int(IntWidth::I64), BinaryOp::BitAnd, 0b1100, 0b1010),
        ControlFlow::Continue(Value::Number(0b1000))
    );
    assert_eq!(
        bin(Type::Int(IntWidth::I64), BinaryOp::BitXor, 0b1100, 0b1010),
        ControlFlow::Continue(Value::Number(0b0110))
    );
    assert_eq!(
        bin(Type::Int(IntWidth::I64), BinaryOp::BitOr, 0b1100, 0b1010),
        ControlFlow::Continue(Value::Number(0b1110))
    );
    assert_eq!(
        bin(Type::Int(IntWidth::I64), BinaryOp::ShiftLeft, 1, 63),
        ControlFlow::Continue(Value::Number(i64::MIN))
    );
    assert_eq!(
        bin(Type::Int(IntWidth::I64), BinaryOp::ShiftRight, -8, 1),
        ControlFlow::Continue(Value::Number(-4))
    );
    assert_eq!(
        bin(Type::Int(IntWidth::U8), BinaryOp::ShiftRight, 0x80, 1),
        ControlFlow::Continue(Value::Number(0x40))
    );
    assert_eq!(
        bin(Type::Int(IntWidth::I8), BinaryOp::ShiftLeft, 1, 7),
        ControlFlow::Continue(Value::Number(-128))
    );
}

#[test]
fn eval_locals() {
    let foo = starstream_types::Identifier::anon("foo");
    let bar = starstream_types::Identifier::anon("bar");
    let block = TypedBlock {
        statements: vec![
            TypedStatement::VariableDeclaration {
                public: false,
                mutable: true,
                pattern: TypedPattern::Binding(foo.clone()),
                value: Spanned::none(TypedExpr::new(
                    Type::int(),
                    TypedExprKind::Literal(Literal::Integer(IntegerLiteral::from(6))),
                )),
                else_branch: None,
            },
            TypedStatement::Assignment {
                target: foo.clone(),
                value: Spanned::none(TypedExpr::new(
                    Type::int(),
                    TypedExprKind::Binary {
                        op: BinaryOp::Multiply,
                        left: Box::new(Spanned::none(TypedExpr::new(
                            Type::int(),
                            TypedExprKind::from(foo.clone()),
                        ))),
                        right: Box::new(Spanned::none(TypedExpr::new(
                            Type::int(),
                            TypedExprKind::Literal(Literal::Integer(IntegerLiteral::from(3))),
                        ))),
                    },
                )),
            },
            TypedStatement::Assignment {
                target: bar.clone(),
                value: Spanned::none(TypedExpr::new(
                    Type::int(),
                    TypedExprKind::from(foo.clone()),
                )),
            },
        ],
        tail_expression: None,
    };
    let mut locals = Locals::default();
    locals
        .vars
        .insert("bar".to_owned(), Rc::new(Cell::new(Value::Unit)));
    assert_eq!(
        eval_block(&block, &locals),
        ControlFlow::Continue(Value::Unit),
    );
    assert_eq!(locals.get("bar"), Value::Number(18));
}

// ----------------------------------------------------------------------------
// Variable semantics

#[derive(Debug, Default, Clone)]
pub struct Locals {
    vars: BTreeMap<String, Rc<Cell<Value>>>,
}

impl Locals {
    fn get(&self, name: &str) -> Value {
        if let Some(value) = self.vars.get(name) {
            value.get()
        } else {
            panic!("unknown variable {name:?}")
        }
    }

    fn set(&self, name: &str, value: Value) {
        if let Some(cell) = self.vars.get(name) {
            cell.set(value);
        } else {
            panic!("unknown variable {name:?}")
        }
    }
}

// ----------------------------------------------------------------------------
// Value semantics

#[derive(Debug, Clone, Copy)]
pub enum Value {
    Unit,
    // Primitive values
    Number(i64),
    Boolean(bool),
}

impl From<i64> for Value {
    fn from(value: i64) -> Self {
        Value::Number(value)
    }
}

impl From<bool> for Value {
    fn from(value: bool) -> Self {
        Value::Boolean(value)
    }
}

impl Value {
    #[must_use]
    pub fn to_bool(&self) -> bool {
        match *self {
            Value::Boolean(v) => v,
            _ => panic!("Not convertible to boolean: {self:?}"),
        }
    }
}

impl Add for Value {
    type Output = Value;

    fn add(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs + rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} + {rhs:?}"),
        }
    }
}

impl Sub for Value {
    type Output = Value;

    fn sub(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs - rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} - {rhs:?}"),
        }
    }
}

impl Mul for Value {
    type Output = Value;

    fn mul(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs * rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} * {rhs:?}"),
        }
    }
}

fn div_floor(lhs: i64, rhs: i64) -> i64 {
    // Based on core::num::int_macros::div_floor
    let d = lhs / rhs;
    let r = lhs % rhs;
    let correction = (lhs ^ rhs) >> (i64::BITS - 1);
    if r != 0 { d + correction } else { d }
}

impl Div for Value {
    type Output = Value;

    fn div(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(div_floor(lhs, rhs)),
            (lhs, rhs) => panic!("bad: {lhs:?} / {rhs:?}"),
        }
    }
}

impl Rem for Value {
    type Output = Value;

    fn rem(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => {
                Value::Number(lhs - div_floor(lhs, rhs) * rhs)
            }
            (lhs, rhs) => panic!("bad: {lhs:?} % {rhs:?}"),
        }
    }
}

impl Neg for Value {
    type Output = Value;

    fn neg(self) -> Self::Output {
        match self {
            Value::Number(lhs) => Value::Number(-lhs),
            lhs => panic!("bad: -{lhs:?}"),
        }
    }
}

impl Not for Value {
    type Output = Value;

    fn not(self) -> Self::Output {
        match self {
            Value::Boolean(lhs) => Value::Boolean(!lhs),
            lhs => panic!("bad: !{lhs:?}"),
        }
    }
}

/*
impl Value {
    pub fn bitnot(self) -> Value {
        match (self) {
            Value::Number(lhs) => Value::Number(!lhs),
            lhs => panic!("bad: ~{lhs:?}"),
        }
    }
}

impl BitAnd for Value {
    type Output = Value;

    fn bitand(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Boolean(lhs), Value::Boolean(rhs)) => Value::Boolean(lhs & rhs),
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs & rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} & {rhs:?}"),
        }
    }
}

impl BitOr for Value {
    type Output = Value;

    fn bitor(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Boolean(lhs), Value::Boolean(rhs)) => Value::Boolean(lhs | rhs),
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs | rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} | {rhs:?}"),
        }
    }
}

impl BitXor for Value {
    type Output = Value;

    fn bitxor(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs ^ rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} ^ {rhs:?}"),
        }
    }
}

impl Shl for Value {
    type Output = Value;

    fn shl(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs << rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} << {rhs:?}"),
        }
    }
}

impl Shr for Value {
    type Output = Value;

    fn shr(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (Value::Number(lhs), Value::Number(rhs)) => Value::Number(lhs >> rhs),
            (lhs, rhs) => panic!("bad: {lhs:?} >> {rhs:?}"),
        }
    }
}
*/

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Value::Unit, Value::Unit) => true,
            (Value::Number(lhs), Self::Number(rhs)) => lhs == rhs,
            (Value::Boolean(lhs), Self::Boolean(rhs)) => lhs == rhs,
            _ => false,
        }
    }
}

impl PartialOrd for Value {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        match (self, other) {
            (Value::Number(lhs), Value::Number(rhs)) => Some(lhs.cmp(rhs)),
            (Value::Boolean(lhs), Value::Boolean(rhs)) => Some(lhs.cmp(rhs)),
            _ => None,
        }
    }
}

#[test]
fn divmod() {
    let lhs = Value::Number(3);
    let rhs = Value::Number(16);

    assert_eq!(lhs / rhs, Value::Number(0));
    assert_eq!(lhs % rhs, Value::Number(3));

    assert_eq!(-lhs / rhs, Value::Number(-1));
    assert_eq!(-lhs % rhs, Value::Number(13));

    assert_eq!(lhs / -rhs, Value::Number(-1));
    assert_eq!(lhs % -rhs, Value::Number(-13));

    assert_eq!(-lhs / -rhs, Value::Number(0));
    assert_eq!(-lhs % -rhs, Value::Number(-3));
}
