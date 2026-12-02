//! Lower the shared typed AST into the interpreter's executable representation.

use crate::image::{
    AggregateType, Arguments, Code, Entries, Entrypoints, Expression, Image, Instruction, Operand, Operands, Program,
    ValueData, ValueType,
};
use crate::integer::{IntegerOperator, Operator};
use crate::lower_utxo::LowerResources;
use k::builtin::{Int, List, list};
use starstream_syntax::{IntegerType, PrimitiveType};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::{
    Body, CheckedResult, Definition, Expr, Operation, ResultType, TypedBody, TypedDefinition,
    TypedExpression, TypedOperator,
};

#[k::function(partial, internal)]
pub fn LowerProgram(definitions: k::Term<List<TypedDefinition>>) -> k::Term<Program> {
    Image::Functions(
        LowerScripts(definitions, 0, Entries::End()),
        Entries::End(),
        LowerResources(definitions, 0),
    )
}

#[k::function(partial, internal)]
pub fn LowerScripts(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    scripts: k::Term<Entrypoints>,
) -> k::Term<Entrypoints>;

#[k::function(partial, internal)]
pub fn LowerScript(
    definition: k::Term<TypedDefinition>,
    rest: k::Term<Entrypoints>,
) -> k::Term<Entrypoints>;

#[k::function(partial, internal)]
pub fn LowerTypedBody(body: k::Term<TypedBody>, result: k::Term<CheckedResult>) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn LowerTypedExpression(expression: k::Term<TypedExpression>) -> k::Term<Operand>;

#[k::function(partial, internal)]
pub fn LowerTypedOperation(op: k::Term<TypedOperator>) -> k::Term<IntegerOperator>;

k::equations! {
    for LowerScripts;
    #[k::requires(index < list::size(definitions))]
    next_script: (definitions, index, scripts) =>
        LowerScripts(definitions, index + 1, LowerScript(list::get(definitions, index), scripts));
    #[k::requires(index == list::size(definitions))]
    all_scripts: (definitions, index, scripts) => scripts;
}

k::equations! {
    for LowerScript;
    host_imports: (Definition::HostImports(_), rest) => rest;
    path_dependency: (Definition::PathDependency(_, _), rest) => rest;
    contract_declaration: (Definition::Contract(), rest) => rest;
    abi_declaration: (Definition::Abi(_, _), rest) => rest;
    utxo_declaration: (Definition::Utxo(_, _, _), rest) => rest;
    script: (Definition::Script(name, _, result, body), rest) =>
        Entries::Entry(name, LowerTypedBody(body, result), rest);
}

#[k::function(total, internal)]
pub fn RuntimeResult(ty: k::Term<CheckedResult>) -> k::Term<ValueType>;

k::equations! {
    for RuntimeResult;
    unit_result: (ResultType::Unit()) => AggregateType::Unit();
}

#[k::equation]
fn runtime_scalar_result(
    ty: PrimitiveType,
    k::term![RuntimeResult(ty)]: k::Term<ValueType>,
) -> k::Term<ValueType> {
    ty
}

k::equations! {
    for LowerTypedBody;
    call_host: (Body::Call(Callee::Host(function), arguments, expected, slot, next), result) =>
        Instruction::HostCall(function, LowerArguments(arguments, 0), RuntimeResult(expected), slot, LowerTypedBody(next, result));
    call_script: (Body::Call(Callee::Script(name), arguments, _, slot, next), result) =>
        Instruction::Call(name, LowerArguments(arguments, 0), slot, LowerTypedBody(next, result));
    bind_local: (Body::Let(_, slot, _, _, value, next), result) =>
        Instruction::SetLocal(slot, LowerTypedExpression(value), LowerTypedBody(next, result));
    assign_storage: (Body::StorageWrite(field, value, next), result) =>
        Instruction::Store(field, LowerTypedExpression(value), LowerTypedBody(next, result));
    resume: (Body::Resume(), _) => Instruction::Resume();
    assign_local: (Body::Assign(slot, value, next), result) =>
        Instruction::SetLocal(slot, LowerTypedExpression(value), LowerTypedBody(next, result));
    discard_value: (Body::Discard(value, next), result) =>
        Instruction::Discard(LowerTypedExpression(value), LowerTypedBody(next, result));
    tail: (Body::Tail(value), result) => Instruction::Return(RuntimeResult(result), LowerTypedExpression(value));
    explicit_return: (Body::Return(value), result) =>
        Instruction::Return(RuntimeResult(result), LowerTypedExpression(value));
    conditional: (Body::If(condition, yes, no), result) =>
        Instruction::Branch(LowerTypedExpression(condition),
            LowerTypedBody(yes, result), LowerTypedBody(no, result));
}

k::equations! {
    for LowerTypedExpression;
    unit_value: (Expr::Unit()) => Expression::Constant(ValueData::Unit());
    disclosed_value: (Expr::Disclose(value)) => LowerTypedExpression(value);
    read_storage: (Expr::StorageRead(field, _)) => Expression::Load(field);
    read_local: (Expr::Local(slot, _)) => Expression::Local(slot);
    integer: (Expr::Integer(value, _)) => Expression::Constant(value);
    boolean: (Expr::Boolean(value)) => Expression::Constant(value);
    argument: (Expr::Argument(slot, _)) => Expression::Argument(slot);
    equality: (Expr::Binary(Operation::Equal(), _, left, right)) =>
        Expression::Equal(LowerTypedExpression(left), LowerTypedExpression(right));
}

#[k::equation(owise)]
fn integer_expression(
    op: TypedOperator,
    width: IntegerType,
    left: TypedExpression,
    right: TypedExpression,
    k::term![LowerTypedExpression(Expr::Binary(op, width, left, right))]: k::Term<Operand>,
) -> k::Term<Operand> {
    Expression::IntegerOp(
        LowerTypedOperation(op),
        width,
        LowerTypedExpression(left),
        LowerTypedExpression(right),
    )
}

k::equations! {
    for LowerTypedOperation;
    add: (Operation::Add()) => Operator::Plus();
    subtract: (Operation::Subtract()) => Operator::Minus();
    multiply: (Operation::Multiply()) => Operator::Times();
    divide: (Operation::Divide()) => Operator::Quotient();
    remainder: (Operation::Remainder()) => Operator::Remainder();
}

#[k::equation]
fn negate_expression(
    width: IntegerType,
    operand: TypedExpression,
    k::term![LowerTypedExpression(Expr::Negate(width, operand))]: k::Term<Operand>,
) -> k::Term<Operand> {
    Expression::IntegerOp(
        Operator::Minus(),
        width,
        Expression::Constant(0),
        LowerTypedExpression(operand),
    )
}

#[k::function(partial, internal)]
pub fn LowerArguments(arguments: k::Term<List<TypedExpression>>, index: k::Term<Int>) -> k::Term<Operands>;

k::equations! {
    for LowerArguments;
    #[k::requires(index < list::size(arguments))]
    next_argument: (arguments, index) =>
        Arguments::Next(LowerTypedExpression(list::get(arguments, index)), LowerArguments(arguments, index + 1));
    #[k::requires(index == list::size(arguments))]
    all_arguments: (_, _) => Arguments::End();
}
