//! Lower checked bodies to guest code, including local result continuations.

use crate::image::{
    AggregateType, Code, CompiledHandler, CompiledVariant, Entries, Entrypoints, HandlerCode,
    Image, Instruction, Program, ValueType, VariantBranch,
};
use crate::integer::{IntegerOperator, Operator};
use crate::lower_utxo::{LowerResources, YieldMethods};
use crate::lower_value::{
    Child, EmitPreparation, OperandPlan, OperandsYield, PlanValue, PlanValues, Preparation,
    PreparationYields, Prepare, Temporary, Use, UseValue, Value, ValuePlan, ValueYields, Values,
};
use k::builtin::{Int, List, list};
use starstream_syntax::PrimitiveType;
use starstream_typed_ast::aggregate::{Arm, TypedVariantArm};
use starstream_typed_ast::call::{CallTarget, Callee};
use starstream_typed_ast::effect::{Handler, TypedHandler};
use starstream_typed_ast::utxo::TypedUtxoPart;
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
pub fn LowerTypedBody(body: k::Term<TypedBody>, result: k::Term<CheckedResult>) -> k::Term<Code> {
    LowerAt(
        body,
        RuntimeResult(result),
        Exit::Return(),
        1,
        Context::Function(),
    )
}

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
    aggregate_declaration: (Definition::Aggregate(_, _), rest) => rest;
    utxo_declaration: (Definition::Utxo(_, _, _), rest) => rest;
    token_declaration: (Definition::Token(_, _, _), rest) => rest;
    helper_declaration: (Definition::Helper(_, _, _, _), rest) => rest;
    event_declaration: (Definition::Event(_, _), rest) => rest;
    effect_declaration: (Definition::Effect(_, _, _), rest) => rest;
    test_declaration: (Definition::Test(_, _), rest) => rest;
    script: (Definition::Script(name, _, result, body), rest) =>
        Entries::Entry(name, LowerTypedBody(body, result), rest);
}

k::sorts! { BlockExit; LowerContext; }

#[k::constructors(sort = BlockExit, result = k::KResult, internal)]
pub enum Exit {
    #[k::syntax("#returnBlockValue")]
    Return(),
    #[k::syntax("#continueBlock({next})")]
    Continue { next: Code },
    #[k::syntax("#storeBlockValue({slot}, {next})")]
    Store { slot: Int, next: Code },
}

#[k::constructors(sort = LowerContext, result = k::KResult, internal)]
pub enum Context {
    #[k::syntax("#lowerFunction")]
    Function(),
    #[k::syntax("#lowerConstructorAt({parts}, {point})")]
    Constructor {
        parts: List<TypedUtxoPart>,
        point: Int,
    },
}

#[k::function(partial, internal)]
pub fn LowerAt(
    body: k::Term<TypedBody>,
    result: k::Term<ValueType>,
    exit: k::Term<BlockExit>,
    site: k::Term<Int>,
    context: k::Term<LowerContext>,
) -> k::Term<Code>;

#[k::function(partial, internal)]
pub fn LowerTypedOperation(op: k::Term<TypedOperator>) -> k::Term<IntegerOperator>;

#[k::function(total, internal)]
pub fn RuntimeResult(ty: k::Term<CheckedResult>) -> k::Term<ValueType>;

k::equations! {
    for RuntimeResult;
    unit_result: (ResultType::Unit()) => AggregateType::Unit();
    tuple_result: (ResultType::Tuple(members)) => AggregateType::Tuple(members);
    record_result: (ResultType::Record(fields)) => AggregateType::Record(fields);
    enum_result: (ResultType::Enum(representation, variants)) => AggregateType::Enum(representation, variants);

    concrete_utxo_result: (ResultType::Resource(declaration)) => AggregateType::Resource(declaration);
    erased_utxo_result: (ResultType::AnyUtxo()) => AggregateType::AnyUtxo();
    concrete_token_result: (ResultType::ConcreteToken(declaration)) => AggregateType::ConcreteToken(declaration);
    nominal_abi_result: (ResultType::Abi(declaration)) => AggregateType::Abi(declaration);
}

#[k::equation]
fn runtime_scalar_result(
    ty: PrimitiveType,
    k::term![RuntimeResult(ty)]: k::Term<ValueType>,
) -> k::Term<ValueType> {
    ty
}

k::equations! {
    for LowerAt;
    call: (Body::Call(callee, arguments, expected, slot, next), result, exit, site, context) =>
        LowerStatementCall(callee, PlanValues(arguments, Child(site, 1)), expected, slot,
            LowerAt(next, result, exit, Child(site, 2), AfterArguments(context, arguments)), result, context);
    bind_local: (Body::Let(_, slot, _, _, value, next), result, exit, site, context) =>
        LowerAt(Body::Assign(slot, value, next), result, exit, site, context);
    bind_value_local: (Body::LetValue(_, slot, _, _, value, next), result, exit, site, context) =>
        LowerAt(Body::Assign(slot, value, next), result, exit, site, context);
    bind_resource: (Body::LetResource(_, slot, _, value, next), result, exit, site, context) =>
        LowerAt(Body::Assign(slot, value, next), result, exit, site, context);
    assign_local: (Body::Assign(slot, value, next), result, exit, site, context) =>
        UseValue(PlanValue(value, Child(site, 1)),
            Use::Local(slot, LowerAt(next, result, exit, Child(site, 2), AfterExpression(context, value))), result, context);
    assign_captured_place: (Body::AssignCapture(slot, value, next), result, exit, site, context) =>
        UseValue(PlanValue(value, Child(site, 1)),
            Use::Capture(slot, LowerAt(next, result, exit, Child(site, 2), context)), result, context);
    assign_storage: (Body::StorageWrite(field, value, next), result, exit, site, context) =>
        UseValue(PlanValue(value, Child(site, 1)),
            Use::Storage(field, LowerAt(next, result, exit, Child(site, 2), AfterExpression(context, value))), result, context);
    discard_value: (Body::Discard(value, next), result, exit, site, context) =>
        UseValue(PlanValue(value, Child(site, 1)),
            Use::Ignore(LowerAt(next, result, exit, Child(site, 2), AfterExpression(context, value))), result, context);
    resume: (Body::Resume(), _, _, _, _) => Instruction::Resume();
    yield_point: (Body::Yield(abis, next), result, exit, site, Context::Constructor(parts, point)) =>
        Instruction::Suspend(point, YieldMethods(parts, 0, abis),
            LowerAt(next, result, exit, Child(site, 1), Context::Constructor(parts, point + 1)));
    tail: (Body::Tail(value), result, Exit::Return(), site, context) => LowerReturn(value, result, site, context);
    continue_after_tail: (Body::Tail(value), result, Exit::Continue(next), site, context) =>
        UseValue(PlanValue(value, Child(site, 1)), Use::Ignore(next), result, context);
    result_after_tail: (Body::Tail(value), result, Exit::Store(slot, next), site, context) =>
        UseValue(PlanValue(value, Child(site, 1)), Use::Local(slot, next), result, context);
    explicit_return: (Body::Return(value), result, _, site, context) => LowerReturn(value, result, site, context);
    unreachable_suffix: (Body::UnreachableSuffix(terminal, _), result, exit, site, context) =>
        LowerAt(terminal, result, exit, site, context);
    conditional: (Body::If(condition, yes, no), result, exit, site, context) =>
        LowerConditional(condition, yes, no, result, exit, site, context);
    conditional_statement: (Body::IfThen(condition, yes, no, next), result, exit, site, context) =>
        LowerConditional(condition, yes, no, result,
            Exit::Continue(LowerAt(next, result, exit, Child(site, 4),
                AfterBody(AfterBody(AfterExpression(context, condition), yes), no))),
            site, context);
    match_variants: (Body::MatchVariants(subject, arms), result, exit, site, context) =>
        UseValue(PlanValue(subject, Child(site, 1)),
            Use::Match(LowerVariantArms(arms, result, exit, Child(site, 2), AfterExpression(context, subject))),
            result, context);
    while_statement: (Body::While(condition, body, next), result, exit, site, context) =>
        LowerWhile(PlanValue(condition, Child(site, 1)), Temporary(site),
            LowerAt(body, result, Exit::Continue(Instruction::RepeatWhile()), Child(site, 2),
                AfterExpression(context, condition)),
            LowerAt(next, result, exit, Child(site, 3), AfterBody(AfterExpression(context, condition), body)),
            result, context);
    try_statement: (Body::TryWith(subject, handlers, next), result, exit, site, Context::Function()) =>
        Instruction::Try(
            LowerAt(subject, result, Exit::Continue(Instruction::FinishTry()), Child(site, 1), Context::Function()),
            LowerHandlers(handlers, 0), LowerAt(next, result, exit, Child(site, 2), Context::Function()));
    // A return in the protected body uses the ordinary scope unwinder.
    // Only the continuation outside the handler may suspend the constructor.
    #[k::requires(BodyYields(subject) == 0)]
    constructor_try_statement: (Body::TryWith(subject, handlers, next), result, exit, site, context @ Context::Constructor(_, _)) =>
        Instruction::Try(
            LowerAt(subject, result, Exit::Continue(Instruction::FinishTry()), Child(site, 1), Context::Function()),
            LowerHandlers(handlers, 0), LowerAt(next, result, exit, Child(site, 2), context));
}

#[k::function(partial)]
fn LowerStatementCall(
    callee: k::Term<CallTarget>,
    plan: k::Term<OperandPlan>,
    expected: k::Term<CheckedResult>,
    slot: k::Term<Int>,
    next: k::Term<Code>,
    result: k::Term<ValueType>,
    context: k::Term<LowerContext>,
) -> k::Term<Code>;

k::equations! {
    for LowerStatementCall;
    call_host: (Callee::Host(function), Values::Plan(arguments, preparation), expected, slot, next, result, context) =>
        EmitPreparation(preparation, Instruction::HostCall(function, arguments, RuntimeResult(expected), slot, next), result, context);
    call_script: (Callee::Script(name), Values::Plan(arguments, preparation), _, slot, next, result, context) =>
        EmitPreparation(preparation, Instruction::Call(name, arguments, slot, next), result, context);
}

#[k::function(partial)]
fn LowerConditional(
    condition: k::Term<TypedExpression>,
    yes: k::Term<TypedBody>,
    no: k::Term<TypedBody>,
    result: k::Term<ValueType>,
    exit: k::Term<BlockExit>,
    site: k::Term<Int>,
    context: k::Term<LowerContext>,
) -> k::Term<Code> {
    let branch_context = AfterExpression(context, condition);
    UseValue(
        PlanValue(condition, Child(site, 1)),
        Use::Branch(
            LowerAt(yes, result, exit, Child(site, 2), branch_context),
            LowerAt(
                no,
                result,
                exit,
                Child(site, 3),
                AfterBody(branch_context, yes),
            ),
        ),
        result,
        context,
    )
}

#[k::function(partial)]
fn LowerReturn(
    value: k::Term<TypedExpression>,
    result: k::Term<ValueType>,
    site: k::Term<Int>,
    context: k::Term<LowerContext>,
) -> k::Term<Code>;

k::equations! {
    for LowerReturn;
    return_from_function: (value, result, site, Context::Function()) =>
        UseValue(PlanValue(value, Child(site, 1)), Use::Return(result), result, Context::Function());
    retire_instance: (Expr::Unit(), _, _, Context::Constructor(_, _)) => Instruction::Retire();
    #[k::equation(owise)]
    evaluate_before_retirement: (value, result, site, context) =>
        UseValue(PlanValue(value, Child(site, 1)), Use::Ignore(Instruction::Retire()), result, context);
}

#[k::function(partial)]
fn LowerWhile(
    condition: k::Term<ValuePlan>,
    slot: k::Term<Int>,
    body: k::Term<Code>,
    next: k::Term<Code>,
    result: k::Term<ValueType>,
    context: k::Term<LowerContext>,
) -> k::Term<Code>;

k::equations! {
    for LowerWhile;
    ordinary_test: (Value::Plan(condition, Prepare::Ready()), _, body, next, _, _) => Instruction::While(condition, body, next);
    #[k::equation(owise)]
    prepared_test: (condition, slot, body, next, result, context) =>
        Instruction::WhilePrepared(
            UseValue(condition, Use::Local(slot, Instruction::CheckPreparedWhile()), result, context), slot, body, next);
}

#[k::function(partial)]
fn LowerVariantArms(
    arms: k::Term<List<TypedVariantArm>>,
    result: k::Term<ValueType>,
    exit: k::Term<BlockExit>,
    site: k::Term<Int>,
    context: k::Term<LowerContext>,
) -> k::Term<List<VariantBranch>>;

k::equations! {
    for LowerVariantArms;
    no_arms: ([], _, _, _, _) => [];
    next_arm: ([Arm::Case(index, bindings, body), rest @ ..], result, exit, site, context) =>
        list::concat(list::item(CompiledVariant::Case(index, bindings,
            LowerAt(body, result, exit, Child(site, 1), context))),
            LowerVariantArms(rest, result, exit, Child(site, 2), AfterBody(context, body)));
    next_default_arm: ([Arm::Default(body), rest @ ..], result, exit, site, context) =>
        list::concat(list::item(CompiledVariant::Default(LowerAt(body, result, exit, Child(site, 1), context))),
            LowerVariantArms(rest, result, exit, Child(site, 2), AfterBody(context, body)));
}

#[k::function(partial, internal)]
pub fn AfterPrelude(
    context: k::Term<LowerContext>,
    preparation: k::Term<Preparation>,
) -> k::Term<LowerContext>;

#[k::function(partial)]
fn AfterExpression(
    context: k::Term<LowerContext>,
    expression: k::Term<TypedExpression>,
) -> k::Term<LowerContext>;

#[k::function(partial)]
fn AfterArguments(
    context: k::Term<LowerContext>,
    arguments: k::Term<List<TypedExpression>>,
) -> k::Term<LowerContext>;

#[k::function(partial)]
fn AfterBody(context: k::Term<LowerContext>, body: k::Term<TypedBody>) -> k::Term<LowerContext>;

k::equations! {
    for AfterPrelude;
    function_prelude: (Context::Function(), _) => Context::Function();
    constructor_prelude: (Context::Constructor(parts, point), preparation) =>
        Context::Constructor(parts, point + PreparationYields(preparation));
}

k::equations! {
    for AfterExpression;
    function_expression: (Context::Function(), _) => Context::Function();
    constructor_expression: (Context::Constructor(parts, point), expression) =>
        Context::Constructor(parts, point + ExpressionYields(expression));
}

k::equations! {
    for AfterArguments;
    function_arguments: (Context::Function(), _) => Context::Function();
    constructor_arguments: (Context::Constructor(parts, point), arguments) =>
        Context::Constructor(parts, point + ArgumentYields(arguments));
}

k::equations! {
    for AfterBody;
    function_body: (Context::Function(), _) => Context::Function();
    constructor_body: (Context::Constructor(parts, point), body) =>
        Context::Constructor(parts, point + BodyYields(body));
}

#[k::function(partial)]
fn ExpressionYields(expression: k::Term<TypedExpression>) -> k::Term<Int> {
    ValueYields(PlanValue(expression, 1))
}

#[k::function(partial)]
fn ArgumentYields(arguments: k::Term<List<TypedExpression>>) -> k::Term<Int> {
    OperandsYield(PlanValues(arguments, 1))
}

#[k::function(partial, internal)]
pub fn BodyYields(body: k::Term<TypedBody>) -> k::Term<Int>;

#[k::function(partial)]
fn ArmYields(arms: k::Term<List<TypedVariantArm>>) -> k::Term<Int>;

k::equations! {
    for BodyYields;
    at_yield: (Body::Yield(_, next)) => 1 + BodyYields(next);
    in_call: (Body::Call(_, arguments, _, _, next)) => ArgumentYields(arguments) + BodyYields(next);
    in_storage_write: (Body::StorageWrite(_, value, next)) => ExpressionYields(value) + BodyYields(next);
    in_binding: (Body::Let(_, _, _, _, value, next)) => ExpressionYields(value) + BodyYields(next);
    in_value_binding: (Body::LetValue(_, _, _, _, value, next)) => ExpressionYields(value) + BodyYields(next);
    in_resource_binding: (Body::LetResource(_, _, _, value, next)) => ExpressionYields(value) + BodyYields(next);
    in_assignment: (Body::Assign(_, value, next)) => ExpressionYields(value) + BodyYields(next);
    in_capture_assignment: (Body::AssignCapture(_, value, next)) => ExpressionYields(value) + BodyYields(next);
    in_discard: (Body::Discard(value, next)) => ExpressionYields(value) + BodyYields(next);
    in_tail: (Body::Tail(value)) => ExpressionYields(value);
    in_return: (Body::Return(value)) => ExpressionYields(value);
    before_unreachable_suffix: (Body::UnreachableSuffix(terminal, _)) => BodyYields(terminal);
    in_branch: (Body::If(condition, yes, no)) => ExpressionYields(condition) + BodyYields(yes) + BodyYields(no);
    in_followed_branch: (Body::IfThen(condition, yes, no, next)) =>
        ExpressionYields(condition) + BodyYields(yes) + BodyYields(no) + BodyYields(next);
    in_match: (Body::MatchVariants(subject, arms)) => ExpressionYields(subject) + ArmYields(arms);
    in_while: (Body::While(condition, body, next)) => ExpressionYields(condition) + BodyYields(body) + BodyYields(next);
    in_try: (Body::TryWith(subject, _, next)) => BodyYields(subject) + BodyYields(next);
    in_resume: (Body::Resume()) => 0;
}

k::equations! {
    for ArmYields;
    final_arm: ([]) => 0;
    current_arm: ([Arm::Case(_, _, body), rest @ ..]) => BodyYields(body) + ArmYields(rest);
    current_default: ([Arm::Default(body), rest @ ..]) => BodyYields(body) + ArmYields(rest);
}

#[k::function(partial, internal)]
pub fn LowerHandlers(
    handlers: k::Term<List<TypedHandler>>,
    index: k::Term<Int>,
) -> k::Term<List<HandlerCode>>;

#[k::function(partial, internal)]
pub fn LowerHandler(handler: k::Term<TypedHandler>) -> k::Term<HandlerCode>;

k::equations! {
    for LowerHandlers;
    #[k::requires(index < list::size(handlers))]
    next_handler: (handlers, index) =>
        list::concat(list::item(LowerHandler(list::get(handlers, index))), LowerHandlers(handlers, index + 1));
    #[k::requires(index == list::size(handlers))]
    all_handlers: (handlers, index) => list::empty();
}

k::equations! {
    for LowerHandler;
    capturing_handler: (Handler::CapturingClause(effect, parameters, result, captures, body)) =>
        CompiledHandler::CapturingClause(effect, parameters, result, captures, LowerAt(body, result, Exit::Return(), 1, Context::Function()));
    scoped_handler: (Handler::Clause(effect, parameters, result, body)) =>
        CompiledHandler::Clause(effect, parameters, result, LowerAt(body, result, Exit::Return(), 1, Context::Function()));
}

k::equations! {
    for LowerTypedOperation;
    add: (Operation::Add()) => Operator::Plus();
    subtract: (Operation::Subtract()) => Operator::Minus();
    multiply: (Operation::Multiply()) => Operator::Times();
    divide: (Operation::Divide()) => Operator::Quotient();
    remainder: (Operation::Remainder()) => Operator::Remainder();
    bit_and: (Operation::BitAnd()) => Operator::BitAnd();
    bit_xor: (Operation::BitXor()) => Operator::BitXor();
    bit_or: (Operation::BitOr()) => Operator::BitOr();
    shift_left: (Operation::ShiftLeft()) => Operator::ShiftLeft();
    shift_right: (Operation::ShiftRight()) => Operator::ShiftRight();
    less_than: (Operation::Less()) => Operator::Less();
    less_than_or_equal: (Operation::LessEqual()) => Operator::LessEqual();
    greater_than: (Operation::Greater()) => Operator::Greater();
    greater_than_or_equal: (Operation::GreaterEqual()) => Operator::GreaterEqual();
}
