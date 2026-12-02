//! Function signatures, scalar expressions and structured control flow.

#![allow(dead_code)]

use crate::component::WitName;
use crate::integer::{EmitArithmetic, Intrinsics, WasmType};
use k::builtin::{Bool, Int, List, list, string};
use starstream_syntax::{IntegerType, PrimitiveType, Type};
use starstream_typed_ast::{
    Body, CheckedResult, Definition, Expr, Operation, Parameter, ResultType, TypedBody,
    TypedDefinition, TypedExpression, TypedParameter,
};

#[k::function(partial, internal)]
pub fn EmitModule(
    definitions: k::Term<List<TypedDefinition>>,
    checked: k::Term<Bool>,
) -> k::Term<string::String> {
    Join(
        "(module",
        Intrinsics(),
        EmitFunctions(definitions, 0, checked),
        ")",
    )
}

#[k::function(partial, internal)]
pub fn EmitFunctions(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitFunction(
    definition: k::Term<TypedDefinition>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitParameters(
    parameters: k::Term<List<TypedParameter>>,
    index: k::Term<Int>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitParameter(parameter: k::Term<TypedParameter>) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitBlock(
    body: k::Term<TypedBody>,
    result: k::Term<CheckedResult>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitExpression(
    expression: k::Term<TypedExpression>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn PrimitiveOf(expression: k::Term<TypedExpression>) -> k::Term<PrimitiveType>;

#[k::function(total, internal)]
pub fn Join(
    first: k::Term<string::String>,
    second: k::Term<string::String>,
    third: k::Term<string::String>,
    fourth: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(first, string::concat(second, string::concat(third, fourth)))
}

#[k::function(total, internal)]
pub fn Unary(
    operation: k::Term<string::String>,
    operand: k::Term<string::String>,
) -> k::Term<string::String> {
    Join("(", operation, string::concat(" ", operand), ")")
}

#[k::function(total, internal)]
pub fn Binary(
    operation: k::Term<string::String>,
    left: k::Term<string::String>,
    right: k::Term<string::String>,
) -> k::Term<string::String> {
    Unary(operation, Join(left, " ", right, ""))
}

k::equations! {
    for EmitFunctions;
    #[k::requires(index == list::size(definitions))]
    functions_done: (definitions, index, _) => "";
    #[k::requires(index < list::size(definitions))]
    functions_next: (definitions, index, checked) => string::concat(
        EmitFunction(list::get(definitions, index), checked), EmitFunctions(definitions, index + 1, checked));
}

k::equations! {
    for EmitFunction;
    script: (Definition::Script(name, parameters, result, body), checked) =>
        Join(Join("(func (export \"", WitName(name), "\")", EmitParameters(parameters, 0)),
            WasmResult(result), EmitLocals(body), string::concat(EmitBlock(body, result, checked), ")"));
}

k::equations! {
    for EmitParameters;
    #[k::requires(index == list::size(parameters))]
    parameters_done: (parameters, index) => "";
    #[k::requires(index < list::size(parameters))]
    parameters_next: (parameters, index) => string::concat(
        EmitParameter(list::get(parameters, index)), EmitParameters(parameters, index + 1));
}

k::equations! {
    for EmitParameter;
    parameter: (Parameter::Parameter(_, _, ty)) => Unary("param", WasmType(ty));
}

#[k::function(total, internal)]
pub fn LocalName(slot: k::Term<Int>) -> k::Term<string::String> {
    string::concat("$local", string::from_int(slot))
}

#[k::function(partial, internal)]
pub fn EmitLocals(body: k::Term<TypedBody>) -> k::Term<string::String>;

k::equations! {
    for EmitLocals;
    define_local: (Body::Let(_, slot, ty, _, _, next)) =>
        string::concat(Binary("local", LocalName(slot), WasmType(ty)), EmitLocals(next));
    locals_after_assignment: (Body::Assign(_, _, next)) => EmitLocals(next);
    locals_after_discard: (Body::Discard(_, next)) => EmitLocals(next);
    branch_locals: (Body::If(_, yes, no)) => string::concat(EmitLocals(yes), EmitLocals(no));
    #[k::equation(owise)]
    no_locals: (_) => "";
}

#[k::function(total, internal)]
pub fn WasmResult(result: k::Term<CheckedResult>) -> k::Term<string::String>;

k::equations! {
    for WasmResult;
    unit_result: (ResultType::Unit()) => "";
}

#[k::equation]
fn wasm_scalar_result(
    ty: PrimitiveType,
    k::term![WasmResult(ty)]: k::Term<string::String>,
) -> k::Term<string::String> {
    Unary("result", WasmType(ty))
}

k::equations! {
    for EmitBlock;
    initialize: (Body::Let(_, slot, _, _, value, next), result, checked) =>
        string::concat(Binary("local.set", LocalName(slot), EmitExpression(value, checked)),
            EmitBlock(next, result, checked));
    assign: (Body::Assign(slot, value, next), result, checked) =>
        string::concat(Binary("local.set", LocalName(slot), EmitExpression(value, checked)),
            EmitBlock(next, result, checked));
    discard_unit: (Body::Discard(Expr::Unit(), next), result, checked) =>
        EmitBlock(next, result, checked);
    #[k::equation(owise)]
    discard: (Body::Discard(value, next), result, checked) =>
        string::concat(Unary("drop", EmitExpression(value, checked)), EmitBlock(next, result, checked));
    tail: (Body::Tail(value), _, checked) => EmitExpression(value, checked);
    explicit_return: (Body::Return(value), _, checked) => EmitExpression(value, checked);
    conditional: (Body::If(condition, yes, no), result, checked) => Unary("if",
        Join(WasmResult(result), EmitExpression(condition, checked),
            Unary("then", EmitBlock(yes, result, checked)), Unary("else", EmitBlock(no, result, checked))));
}

k::equations! {
    for EmitExpression;
    unit_value: (Expr::Unit(), _) => "";
    integer: (Expr::Integer(value, ty), _) =>
        Unary(string::concat(WasmType(ty), ".const"), string::from_int(value));
    true_value: (Expr::Boolean(true), _) => "(i32.const 1)";
    false_value: (Expr::Boolean(false), _) => "(i32.const 0)";
    read_local: (Expr::Local(slot, _), _) => Unary("local.get", LocalName(slot));
    argument: (Expr::Argument(slot, _), _) => Unary("local.get", string::from_int(slot));
    equality: (Expr::Binary(Operation::Equal(), _, left, right), checked) =>
        Binary(string::concat(WasmType(PrimitiveOf(left)), ".eq"),
            EmitExpression(left, checked), EmitExpression(right, checked));
}

#[k::equation(owise)]
fn arithmetic(
    operation: starstream_typed_ast::TypedOperator,
    width: IntegerType,
    left: TypedExpression,
    right: TypedExpression,
    checked: Bool,
    k::term![EmitExpression(
        Expr::Binary(operation, width, left, right),
        checked
    )]: k::Term<string::String>,
) -> k::Term<string::String> {
    EmitArithmetic(
        operation,
        width,
        checked,
        EmitExpression(left, checked),
        EmitExpression(right, checked),
    )
}

k::equations! {
    for PrimitiveOf;
    type_of_integer: (Expr::Integer(_, ty)) => ty;
    type_of_boolean: (Expr::Boolean(_)) => Type::Bool();
    type_of_local: (Expr::Local(_, ty)) => ty;
    type_of_argument: (Expr::Argument(_, ty)) => ty;
    type_of_negation: (Expr::Negate(ty, _)) => ty;
    type_of_binary: (Expr::Binary(_, ty, _, _)) => ty;
}

#[k::equation]
fn emit_negation(
    width: IntegerType,
    operand: TypedExpression,
    checked: Bool,
    k::term![EmitExpression(Expr::Negate(width, operand), checked)]: k::Term<string::String>,
) -> k::Term<string::String> {
    EmitArithmetic(
        Operation::Subtract(),
        width,
        checked,
        Unary(string::concat(WasmType(width), ".const"), "0"),
        EmitExpression(operand, checked),
    )
}
