//! Function signatures, scalar expressions and structured control flow.

#![allow(dead_code)]

use crate::component::{TestExportName, WitName};
use crate::imports::{Format, HostImportName, HostPackages, RenderHostImports};
use crate::integer::{EmitArithmetic, Intrinsics, IsSigned, WasmType};
use k::builtin::{Bool, Int, List, kequal, list, string};
use starstream_syntax::{IntegerType, PrimitiveType, Type};
use starstream_typed_ast::call::{Callee, DeclId};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{
    Body, CheckedResult, Definition, Expr, Operation, Parameter, ResultType, TypedBody,
    TypedDefinition, TypedExpression, TypedParameter,
};

#[k::function(partial, internal)]
pub fn EmitModule(
    definitions: k::Term<List<TypedDefinition>>,
    imports: k::Term<HostPackages>,
    checked: k::Term<Bool>,
) -> k::Term<string::String> {
    RenderModule(imports, "", EmitFunctions(definitions, 0, "", checked))
}

#[k::function(partial, internal)]
pub fn RenderModule(
    imports: k::Term<HostPackages>,
    coordinator_imports: k::Term<string::String>,
    functions: k::Term<string::String>,
) -> k::Term<string::String> {
    Join(
        "(module",
        string::concat(
            RenderHostImports(imports, Format::Core()),
            coordinator_imports,
        ),
        Intrinsics(),
        string::concat(functions, ")"),
    )
}

#[k::function(partial, internal)]
pub fn EmitFunctions(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    module: k::Term<string::String>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitFunction(
    definition: k::Term<TypedDefinition>,
    module: k::Term<string::String>,
    index: k::Term<Int>,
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
    module: k::Term<string::String>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitExpression(
    expression: k::Term<TypedExpression>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitDiscarded(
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
    functions_done: (definitions, index, _, _) => "";
    #[k::requires(index < list::size(definitions))]
    functions_next: (definitions, index, module, checked) => string::concat(
        EmitFunction(list::get(definitions, index), module, index, checked),
        EmitFunctions(definitions, index + 1, module, checked));
}

k::equations! {
    for EmitFunction;
    script: (Definition::Script(name, parameters, result, body), module, _, checked) =>
        RenderFunction(FunctionName(module, name), Join(" (export \"", WitName(name), "\")", ""),
            parameters, result, body, module, checked);
    helper: (Definition::Helper(name, parameters, result, body), module, _, checked) =>
        RenderFunction(FunctionName(module, name), "", parameters, result, body, module, checked);
    test_function: (Definition::Test(_, body), module, index, checked) =>
        RenderFunction(FunctionName(module, TestExportName(module, index)),
            Join(" (export \"", TestExportName(module, index), "\")", ""), [], ResultType::Unit(), body, module, checked);
    contract_header: (Definition::Contract(), _, _, _) => "";
    path_dependency: (Definition::PathDependency(_, _), _, _, _) => "";
    host_imports: (Definition::HostImports(_), _, _, _) => "";
}

#[k::function(partial)]
fn RenderFunction(
    name: k::Term<string::String>,
    export: k::Term<string::String>,
    parameters: k::Term<List<TypedParameter>>,
    result: k::Term<CheckedResult>,
    body: k::Term<TypedBody>,
    module: k::Term<string::String>,
    checked: k::Term<Bool>,
) -> k::Term<string::String> {
    Join(
        Join("(func ", name, export, EmitParameters(parameters, 0)),
        WasmResult(result),
        EmitLocals(body),
        string::concat(EmitBlock(body, result, module, checked), ")"),
    )
}

// Wasm's private identifiers must preserve the source declaration identity.
// Encode code points with delimiters so module paths cannot alias each other.
#[k::function(partial, internal)]
pub fn FunctionName(
    module: k::Term<string::String>,
    name: k::Term<string::String>,
) -> k::Term<string::String> {
    Join(
        "$fn",
        EncodeName(module, 0, "_"),
        "z",
        EncodeName(name, 0, "_"),
    )
}

#[k::function(partial, internal)]
pub fn EncodeName(
    name: k::Term<string::String>,
    index: k::Term<Int>,
    delimiter: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for EncodeName;
    #[k::requires(index == string::length(name))]
    encoded_name: (name, index, _) => "";
    #[k::requires(index < string::length(name))]
    encode_character: (name, index, delimiter) => Join(delimiter,
        string::from_int(string::ord(string::substr(name, index, index + 1))),
        EncodeName(name, index + 1, delimiter), "");
}

#[k::function(partial)]
fn EmitArguments(
    arguments: k::Term<List<TypedExpression>>,
    index: k::Term<Int>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

k::equations! {
    for EmitArguments;
    #[k::requires(index == list::size(arguments))]
    emitted_all_arguments: (arguments, index, _) => "";
    #[k::requires(index < list::size(arguments))]
    emit_next_argument: (arguments, index, checked) => string::concat(
        EmitExpression(list::get(arguments, index), checked), EmitArguments(arguments, index + 1, checked));
}

#[k::function(partial)]
fn EmitCall(
    name: k::Term<string::String>,
    arguments: k::Term<List<TypedExpression>>,
    checked: k::Term<Bool>,
) -> k::Term<string::String> {
    Unary(
        "call",
        string::concat(name, EmitArguments(arguments, 0, checked)),
    )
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
    statement_branch_locals: (Body::IfThen(_, yes, no, next)) =>
        Join(EmitLocals(yes), EmitLocals(no), EmitLocals(next), "");
    loop_locals: (Body::While(_, body, next)) => string::concat(EmitLocals(body), EmitLocals(next));
    call_result_local: (Body::Call(_, _, result, slot, next)) =>
        string::concat(EmitCallLocal(result, slot), EmitLocals(next));
    #[k::equation(owise)]
    no_locals: (_) => "";
}

#[k::function(partial)]
fn EmitCallLocal(result: k::Term<CheckedResult>, slot: k::Term<Int>) -> k::Term<string::String>;

k::equations! {
    for EmitCallLocal;
    no_call_local: (ResultType::Unit(), _) => "";
}

#[k::equation]
fn declare_scalar_call_result(
    result: PrimitiveType,
    slot: Int,
    k::term![EmitCallLocal(result, slot)]: k::Term<string::String>,
) -> k::Term<string::String> {
    Binary("local", LocalName(slot), WasmType(result))
}

#[k::function(partial)]
fn BindCallResult(
    result: k::Term<CheckedResult>,
    slot: k::Term<Int>,
    call: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for BindCallResult;
    unit_call_result: (ResultType::Unit(), _, call) => call;
    #[k::equation(owise)]
    scalar_call_result: (_, slot, call) => Binary("local.set", LocalName(slot), call);
}

#[k::function(total, internal)]
pub fn WasmResult(result: k::Term<CheckedResult>) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn WasmValueResult(result: k::Term<ValueType>) -> k::Term<string::String>;

k::equations! {
    for WasmResult;
    unit_result: (ResultType::Unit()) => "";
}

#[k::equation]
fn wasm_unit_expression_result(
    k::term![WasmValueResult(AggregateType::Unit())]: k::Term<string::String>,
) -> k::Term<string::String> {
    ""
}

#[k::equation]
fn wasm_scalar_expression_result(
    ty: PrimitiveType,
    k::term![WasmValueResult(ty)]: k::Term<string::String>,
) -> k::Term<string::String> {
    Unary("result", WasmType(ty))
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
    initialize: (Body::Let(_, slot, _, _, value, next), result, module, checked) =>
        string::concat(Binary("local.set", LocalName(slot), EmitExpression(value, checked)),
            EmitBlock(next, result, module, checked));
    assign: (Body::Assign(slot, value, next), result, module, checked) =>
        string::concat(Binary("local.set", LocalName(slot), EmitExpression(value, checked)),
            EmitBlock(next, result, module, checked));
    discard: (Body::Discard(value, next), result, module, checked) =>
        string::concat(EmitDiscarded(value, checked), EmitBlock(next, result, module, checked));
    legacy_call: (Body::Call(Callee::Script(name), arguments, returned, slot, next), result, module, checked) =>
        string::concat(BindCallResult(returned, slot, EmitCall(FunctionName(module, name), arguments, checked)),
            EmitBlock(next, result, module, checked));
    host_call: (Body::Call(Callee::Host(function), arguments, returned, slot, next), result, module, checked) =>
        string::concat(BindCallResult(returned, slot, EmitCall(HostImportName(function), arguments, checked)),
            EmitBlock(next, result, module, checked));
    unit_tail: (Body::Tail(value), ResultType::Unit(), _, checked) => EmitDiscarded(value, checked);
    #[k::equation(owise)]
    tail: (Body::Tail(value), _, _, checked) => EmitExpression(value, checked);
    explicit_return: (Body::Return(value), _, _, checked) => Unary("return", EmitExpression(value, checked));
    conditional: (Body::If(condition, yes, no), result, module, checked) => Unary("if",
        Join(WasmResult(result), EmitExpression(condition, checked),
            Unary("then", EmitBlock(yes, result, module, checked)), Unary("else", EmitBlock(no, result, module, checked))));
    statement_conditional: (Body::IfThen(condition, yes, no, next), result, module, checked) =>
        string::concat(
            EmitBlock(Body::If(condition, yes, no), ResultType::Unit(), module, checked),
            EmitBlock(next, result, module, checked));
    loop_statement: (Body::While(condition, body, next), result, module, checked) =>
        string::concat(
            Unary("block $while-exit", Unary("loop $while-head",
                Join(Unary("br_if $while-exit", Unary("i32.eqz", EmitExpression(condition, checked))),
                    EmitBlock(body, ResultType::Unit(), module, checked), "(br $while-head)", ""))),
            EmitBlock(next, result, module, checked));
}

k::equations! {
    for EmitDiscarded;
    ignore_unit: (Expr::Unit(), _) => "";
    ignore_disclosed: (Expr::Disclose(value), checked) => EmitDiscarded(value, checked);
    ignore_unit_conditional: (Expr::If(condition, yes, no, AggregateType::Unit()), checked) =>
        EmitExpression(Expr::If(condition, yes, no, AggregateType::Unit()), checked);
    ignore_unit_call: (Expr::Call(callee, arguments, AggregateType::Unit(), origin), checked) =>
        EmitExpression(Expr::Call(callee, arguments, AggregateType::Unit(), origin), checked);
    #[k::equation(owise)]
    drop_value: (value, checked) => Unary("drop", EmitExpression(value, checked));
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
    disclosed: (Expr::Disclose(value), checked) => EmitExpression(value, checked);
    error: (Expr::Error(), _) => "(unreachable)";
    call_local: (Expr::Call(Callee::Local(DeclId::Declared(module, _, name)), arguments, _, _), checked) =>
        EmitCall(FunctionName(module, name), arguments, checked);
    call_coordinator: (Expr::Call(Callee::Coordinator(DeclId::Declared(module, _, name)), arguments, _, _), checked) =>
        EmitCall(FunctionName(module, name), arguments, checked);
    call_host: (Expr::Call(Callee::Host(function), arguments, _, _), checked) =>
        EmitCall(HostImportName(function), arguments, checked);
    if_expression: (Expr::If(condition, yes, no, result), checked) => Unary("if",
        Join(WasmValueResult(result), EmitExpression(condition, checked),
            Unary("then", EmitExpression(yes, checked)), Unary("else", EmitExpression(no, checked))));
    equality: (Expr::Binary(Operation::Equal(), _, left, right), checked) =>
        Binary(string::concat(WasmType(PrimitiveOf(left)), ".eq"),
            EmitExpression(left, checked), EmitExpression(right, checked));
}

#[k::equation]
fn emit_less_than(
    width: IntegerType,
    left: TypedExpression,
    right: TypedExpression,
    checked: Bool,
    k::term![EmitExpression(
        Expr::Binary(Operation::Less(), width, left, right),
        checked
    )]: k::Term<string::String>,
) -> k::Term<string::String> {
    Binary(
        string::concat(
            WasmType(width),
            kequal::ite(IsSigned(width), ".lt_s", ".lt_u"),
        ),
        EmitExpression(left, checked),
        EmitExpression(right, checked),
    )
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
    type_of_disclosed: (Expr::Disclose(value)) => PrimitiveOf(value);
    type_of_less_than: (Expr::Binary(Operation::Less(), _, _, _)) => Type::Bool();
    #[k::equation(owise)]
    type_of_binary: (Expr::Binary(_, ty, _, _)) => ty;
}

#[k::equation]
fn type_of_conditional(
    result: PrimitiveType,
    k::term![PrimitiveOf(Expr::If(_, _, _, result))]: k::Term<PrimitiveType>,
) -> k::Term<PrimitiveType> {
    result
}

#[k::equation]
fn type_of_call(
    result: PrimitiveType,
    k::term![PrimitiveOf(Expr::Call(_, _, result, _))]: k::Term<PrimitiveType>,
) -> k::Term<PrimitiveType> {
    result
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
