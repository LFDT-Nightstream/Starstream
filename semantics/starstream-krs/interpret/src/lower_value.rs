//! Lower value blocks into code that stores their ordinary result in the activation.

use crate::image::{
    AggregateType, Application, Arguments, Code, Expression, Instruction, Operand,
    OperandApplication, Operands, ValueData, ValueType, VariantBranch,
};
use crate::integer::Operator;
use crate::lower::{AfterPrelude, BodyYields, Exit, LowerAt, LowerContext, LowerTypedOperation};
use k::builtin::{Int, List};
use starstream_syntax::{IntegerType, PrimitiveType, Type};
use starstream_typed_ast::{Expr, Operation, TypedBody, TypedExpression, TypedOperator};

k::sorts! { Preparation; ValuePlan; OperandPlan; ValueUse; }

#[k::constructors(sort = Preparation, result = k::KResult, internal)]
pub enum Prepare {
    #[k::syntax("#valueReady")]
    Ready(),
    #[k::syntax("#saveOperand({slot}, {ty}, {operand})")]
    Save {
        slot: Int,
        ty: ValueType,
        operand: Operand,
    },
    #[k::syntax("#compileValueBody({body}, {slot}, {site})")]
    Block {
        body: TypedBody,
        slot: Int,
        site: Int,
    },
    #[k::syntax("#prepareChoice({condition}, {yes}, {no})")]
    Choice {
        condition: Operand,
        yes: Preparation,
        no: Preparation,
    },
    #[k::syntax("#prepareSequence({first}, {second})")]
    Sequence {
        first: Preparation,
        second: Preparation,
    },
}

#[k::constructors(sort = ValuePlan, result = k::KResult, internal)]
pub enum Value {
    #[k::syntax("#preparedValue({operand}, {preparation})")]
    Plan {
        operand: Operand,
        preparation: Preparation,
    },
}

#[k::constructors(sort = OperandPlan, result = k::KResult, internal)]
pub enum Values {
    #[k::syntax("#preparedOperands({operands}, {preparation})")]
    Plan {
        operands: Operands,
        preparation: Preparation,
    },
}

#[k::constructors(sort = ValueUse, result = k::KResult, internal)]
pub enum Use {
    #[k::syntax("#useCapturedPlace({slot}, {next})")]
    Capture { slot: Int, next: Code },
    #[k::syntax("#useLocal({slot}, {ty}, {next})")]
    Local {
        slot: Int,
        ty: ValueType,
        next: Code,
    },
    #[k::syntax("#useStorage({field}, {next})")]
    Storage {
        field: k::builtin::string::String,
        next: Code,
    },
    #[k::syntax("#discardValueThen({next})")]
    Ignore { next: Code },
    #[k::syntax("#returnPreparedValue({ty})")]
    Return { ty: ValueType },
    #[k::syntax("#choosePreparedBranch({yes}, {no})")]
    Branch { yes: Code, no: Code },
    #[k::syntax("#choosePreparedVariant({arms})")]
    Match { arms: List<VariantBranch> },
}

#[k::function(total, internal)]
pub fn LoweringChild(site: k::Term<Int>, child: k::Term<Int>) -> k::Term<Int> {
    8 * site + child
}

pub use LoweringChild as Child;

// Checked locals are nonnegative. Lowering temporaries have a disjoint namespace.
#[k::function(total, internal)]
pub fn Temporary(site: k::Term<Int>) -> k::Term<Int> {
    0 - site
}

#[k::function(total, internal)]
pub fn Sequence(first: k::Term<Preparation>, second: k::Term<Preparation>) -> k::Term<Preparation>;

k::equations! {
    for Sequence;
    no_first: (Prepare::Ready(), second) => second;
    #[k::equation(owise)]
    sequence_both: (first, second) => Prepare::Sequence(first, second);
}

#[k::function(partial, internal)]
pub fn LoweringPlanValue(value: k::Term<TypedExpression>, site: k::Term<Int>)
-> k::Term<ValuePlan>;

pub use LoweringPlanValue as PlanValue;

#[k::function(partial, internal)]
pub fn PlanValues(
    values: k::Term<List<TypedExpression>>,
    site: k::Term<Int>,
) -> k::Term<OperandPlan>;

#[k::function(partial, internal)]
pub fn Prepend(
    ty: k::Term<ValueType>,
    value: k::Term<ValuePlan>,
    following: k::Term<OperandPlan>,
    site: k::Term<Int>,
) -> k::Term<OperandPlan>;

#[k::function(partial, internal)]
pub fn ApplicationValue(
    operation: k::Term<OperandApplication>,
    values: k::Term<OperandPlan>,
) -> k::Term<ValuePlan>;

k::equations! {
    for PlanValues;
    no_values: ([], _) => Values::Plan(Arguments::End(), Prepare::Ready());
    more_values: ([value, rest @ ..], site) =>
        Prepend(SavedType(value), PlanValue(value, Child(site, 1)), PlanValues(rest, Child(site, 2)), Child(site, 1));
}

k::equations! {
    for Prepend;
    no_later_preparation: (_, Value::Plan(value, before), Values::Plan(rest, Prepare::Ready()), _) =>
        Values::Plan(Arguments::Next(value, rest), before);
    #[k::equation(owise)]
    save_before_later_preparation: (ty, Value::Plan(value, before), Values::Plan(rest, after), site) =>
        Values::Plan(Arguments::Next(Expression::Local(Temporary(site)), rest),
            Sequence(before, Sequence(Prepare::Save(Temporary(site), ty, value), after)));
}

k::equations! {
    for ApplicationValue;
    apply_values: (operation, Values::Plan(operands, preparation)) =>
        Value::Plan(Expression::Apply(operation, operands), preparation);
}

#[k::function(partial)]
fn Choose(
    ty: k::Term<ValueType>,
    condition: k::Term<ValuePlan>,
    yes: k::Term<ValuePlan>,
    no: k::Term<ValuePlan>,
    site: k::Term<Int>,
) -> k::Term<ValuePlan>;

k::equations! {
    for Choose;
    direct_choice: (_, Value::Plan(condition, before), Value::Plan(yes, Prepare::Ready()), Value::Plan(no, Prepare::Ready()), _) =>
        Value::Plan(Expression::Choose(condition, yes, no), before);
    #[k::equation(owise)]
    prepared_choice: (ty, Value::Plan(condition, before), Value::Plan(yes, yes_preparation), Value::Plan(no, no_preparation), site) =>
        Value::Plan(Expression::Local(Temporary(site)),
            Sequence(before, Prepare::Choice(condition,
                Sequence(yes_preparation, Prepare::Save(Temporary(site), ty, yes)),
                Sequence(no_preparation, Prepare::Save(Temporary(site), ty, no)))));
}

#[k::function(partial)]
fn TupleElement(value: k::Term<ValuePlan>, index: k::Term<Int>) -> k::Term<ValuePlan>;

k::equations! {
    for TupleElement;
    project_prepared_tuple: (Value::Plan(value, preparation), index) =>
        Value::Plan(Expression::Element(value, index), preparation);
}

#[k::function(partial)]
fn BinaryValue(
    operation: k::Term<TypedOperator>,
    ty: k::Term<PrimitiveType>,
    args: k::Term<OperandPlan>,
) -> k::Term<ValuePlan>;

k::equations! {
    for BinaryValue;
    equal_values: (Operation::Equal(), _, Values::Plan(Arguments::Next(left, Arguments::Next(right, Arguments::End())), preparation)) =>
        Value::Plan(Expression::Equal(left, right), preparation);
    #[k::equation(owise)]
    boolean_ordering: (op, Type::Bool(), Values::Plan(Arguments::Next(left, Arguments::Next(right, Arguments::End())), preparation)) =>
        Value::Plan(Expression::BooleanOrder(op, left, right), preparation);
}

#[k::equation(owise)]
fn integer_binary(
    op: TypedOperator,
    width: IntegerType,
    left: Operand,
    right: Operand,
    preparation: Preparation,
    k::term![BinaryValue(
        op,
        width,
        Values::Plan(
            Arguments::Next(left, Arguments::Next(right, Arguments::End())),
            preparation
        )
    )]: k::Term<ValuePlan>,
) -> k::Term<ValuePlan> {
    Value::Plan(
        Expression::IntegerOp(LowerTypedOperation(op), width, left, right),
        preparation,
    )
}

#[k::function(partial)]
fn Negate(width: k::Term<IntegerType>, value: k::Term<ValuePlan>) -> k::Term<ValuePlan>;

k::equations! {
    for Negate;
    negate_value: (width, Value::Plan(operand, preparation)) =>
        Value::Plan(Expression::IntegerOp(Operator::Minus(), width, Expression::Constant(0), operand), preparation);
}

k::equations! {
    for PlanValue;
    value_block: (Expr::Block(body, _), site) =>
        Value::Plan(Expression::Local(Temporary(site)), Prepare::Block(body, Temporary(site), Child(site, 1)));
    unit: (Expr::Unit(), _) => Value::Plan(Expression::Constant(ValueData::Unit()), Prepare::Ready());
    integer: (Expr::Integer(value, _), _) => Value::Plan(Expression::Constant(value), Prepare::Ready());
    boolean: (Expr::Boolean(value), _) => Value::Plan(Expression::Constant(value), Prepare::Ready());
    error: (Expr::Error(), _) => Value::Plan(Expression::Error(), Prepare::Ready());
    storage: (Expr::StorageRead(field, _), _) => Value::Plan(Expression::Load(field), Prepare::Ready());
    captured_argument: (Expr::CaptureRead(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    local: (Expr::Local(slot, _), _) => Value::Plan(Expression::Local(slot), Prepare::Ready());
    value_local: (Expr::ValueLocal(slot, _), _) => Value::Plan(Expression::Local(slot), Prepare::Ready());
    resource_local: (Expr::ResourceLocal(slot, _), _) => Value::Plan(Expression::Local(slot), Prepare::Ready());
    argument: (Expr::Argument(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    value_argument: (Expr::ValueArgument(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    resource_argument: (Expr::ResourceArgument(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    disclosed: (Expr::Disclose(value), site) => PlanValue(value, Child(site, 1));
    upcast: (Expr::ResourceUpcast(value, _), site) => PlanValue(value, Child(site, 1));
    // A successful source ABI probe presents the original UTXO through a typed view.
    narrowed_abi: (Expr::NarrowedAbi(value, _), site) => PlanValue(value, Child(site, 1));
    record: (Expr::Record(fields, _), site) => ApplicationValue(Application::Record(), PlanValues(fields, Child(site, 1)));
    record_field: (Expr::RecordField(receiver, field, _), site) =>
        ApplicationValue(Application::RecordField(field), PlanValues([receiver], Child(site, 1)));
    tuple: (Expr::Tuple(members, _), site) => ApplicationValue(Application::Tuple(), PlanValues(members, Child(site, 1)));
    tuple_element: (Expr::TupleElement(tuple, index, _), site) => TupleElement(PlanValue(tuple, Child(site, 1)), index);
    variant: (Expr::Variant(index, fields, _), site) => ApplicationValue(Application::Variant(index), PlanValues(fields, Child(site, 1)));
    call: (Expr::Call(callee, arguments, result, _), site) =>
        ApplicationValue(Application::Call(callee, result), PlanValues(arguments, Child(site, 1)));
    method: (Expr::MethodCall(receiver, callee, arguments, result, _), site) =>
        ApplicationValue(Application::Call(callee, result),
            Prepend(SavedType(receiver), PlanValue(receiver, Child(site, 1)), PlanValues(arguments, Child(site, 2)), Child(site, 1)));
    abi_probe: (Expr::HasAbi(receiver, abi, methods), site) =>
        ApplicationValue(Application::HasAbi(abi, methods), PlanValues([receiver], Child(site, 1)));
    conditional: (Expr::If(condition, yes, no, ty), site) =>
        Choose(ty, PlanValue(condition, Child(site, 1)), PlanValue(yes, Child(site, 2)), PlanValue(no, Child(site, 3)), site);
    emit: (Expr::Emit(event, arguments), site) =>
        ApplicationValue(Application::Emit(event), PlanValues(arguments, Child(site, 1)));
    raise: (Expr::Raise(effect, arguments, result), site) =>
        ApplicationValue(Application::Raise(effect, result), PlanValues(arguments, Child(site, 1)));
    binary: (Expr::Binary(op, ty, left, right), site) =>
        BinaryValue(op, ty, PlanValues([left, right], Child(site, 1)));
    negate: (Expr::Negate(width, value), site) => Negate(width, PlanValue(value, Child(site, 1)));
}

#[k::function(partial, internal)]
pub fn UseValue(
    plan: k::Term<ValuePlan>,
    target: k::Term<ValueUse>,
    result: k::Term<ValueType>,
    scope: k::Term<LowerContext>,
) -> k::Term<Code>;

#[k::function(partial)]
fn UseOperand(value: k::Term<Operand>, target: k::Term<ValueUse>) -> k::Term<Code>;

k::equations! {
    for UseValue;
    execute_prepared_value: (Value::Plan(value, preparation), target, result, scope) =>
        EmitPreparation(preparation, UseOperand(value, target), result, scope);
}

k::equations! {
    for UseOperand;
    assign: (value, Use::Local(slot, ty, next)) => Instruction::SetLocal(slot, ty, value, next);
    store_capture: (value, Use::Capture(slot, next)) => Instruction::SetCapture(slot, value, next);
    store: (value, Use::Storage(field, next)) => Instruction::Store(field, value, next);
    discard: (value, Use::Ignore(next)) => Instruction::Discard(value, next);
    return_value: (value, Use::Return(ty)) => Instruction::Return(ty, value);
    branch: (value, Use::Branch(yes, no)) => Instruction::Branch(value, yes, no);
    choose_variant: (value, Use::Match(arms)) => Instruction::MatchVariant(value, arms);
}

#[k::function(partial, internal)]
pub fn EmitPreparation(
    preparation: k::Term<Preparation>,
    next: k::Term<Code>,
    result: k::Term<ValueType>,
    scope: k::Term<LowerContext>,
) -> k::Term<Code>;

k::equations! {
    for EmitPreparation;
    ready: (Prepare::Ready(), next, _, _) => next;
    save: (Prepare::Save(slot, ty, value), next, _, _) => Instruction::SetLocal(slot, ty, value, next);
    scope_block: (Prepare::Block(body, slot, site), next, result, scope) =>
        LowerAt(body, result, Exit::Store(slot, next), site, scope);
    choose: (Prepare::Choice(condition, yes, no), next, result, scope) =>
        Instruction::Branch(condition, EmitPreparation(yes, next, result, scope),
            EmitPreparation(no, next, result, AfterPrelude(scope, yes)));
    sequence: (Prepare::Sequence(first, second), next, result, scope) =>
        EmitPreparation(first, EmitPreparation(second, next, result, AfterPrelude(scope, first)), result, scope);
}

#[k::function(partial, internal)]
pub fn PreparationYields(preparation: k::Term<Preparation>) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn ValueYields(plan: k::Term<ValuePlan>) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn OperandsYield(plan: k::Term<OperandPlan>) -> k::Term<Int>;

k::equations! {
    for PreparationYields;
    ready_yields: (Prepare::Ready()) => 0;
    save_yields: (Prepare::Save(_, _, _)) => 0;
    block_yields: (Prepare::Block(body, _, _)) => BodyYields(body);
    choice_yields: (Prepare::Choice(_, yes, no)) => PreparationYields(yes) + PreparationYields(no);
    sequence_yields: (Prepare::Sequence(first, second)) => PreparationYields(first) + PreparationYields(second);
}

k::equations! {
    for ValueYields;
    prepared_value_yields: (Value::Plan(_, preparation)) => PreparationYields(preparation);
}

k::equations! {
    for OperandsYield;
    prepared_operands_yield: (Values::Plan(_, preparation)) => PreparationYields(preparation);
}

// Preserve the checked result type when a source local or lowering temporary
// survives a suspension. Comparisons carry their operand width in the AST.
#[k::function(partial, internal)]
pub fn SavedType(expression: k::Term<TypedExpression>) -> k::Term<ValueType>;

k::equations! {
    for SavedType;
    saved_unit: Expr::Unit() => AggregateType::Unit();
    saved_literal: Expr::Integer(_, ty) => ty;
    saved_boolean: Expr::Boolean(_) => Type::Bool();
    saved_unreachable_error: Expr::Error() => AggregateType::Unit();
    saved_storage: Expr::StorageRead(_, ty) => ty;
    saved_capture: Expr::CaptureRead(_, ty) => ty;
    saved_local: Expr::Local(_, ty) => ty;
    saved_value_local: Expr::ValueLocal(_, ty) => ty;
    saved_argument: Expr::Argument(_, ty) => ty;
    saved_value_argument: Expr::ValueArgument(_, ty) => ty;
    saved_resource_local: Expr::ResourceLocal(_, declaration) => AggregateType::Resource(declaration);
    saved_resource_argument: Expr::ResourceArgument(_, declaration) => AggregateType::Resource(declaration);
    saved_upcast: Expr::ResourceUpcast(_, ty) => ty;
    saved_narrowed: Expr::NarrowedAbi(_, declaration) => AggregateType::Abi(declaration);
    saved_disclosed: Expr::Disclose(value) => SavedType(value);
    saved_block: Expr::Block(_, ty) => ty;
    saved_record: Expr::Record(_, ty) => ty;
    saved_field: Expr::RecordField(_, _, ty) => ty;
    saved_tuple: Expr::Tuple(_, ty) => ty;
    saved_element: Expr::TupleElement(_, _, ty) => ty;
    saved_variant: Expr::Variant(_, _, ty) => ty;
    saved_call: Expr::Call(_, _, ty, _) => ty;
    saved_method: Expr::MethodCall(_, _, _, ty, _) => ty;
    saved_probe: Expr::HasAbi(_, _, _) => Type::Bool();
    saved_conditional: Expr::If(_, _, _, ty) => ty;
    saved_emit: Expr::Emit(_, _) => AggregateType::Unit();
    saved_raise: Expr::Raise(_, _, ty) => ty;
    saved_equal: Expr::Binary(Operation::Equal(), _, _, _) => Type::Bool();
    saved_less: Expr::Binary(Operation::Less(), _, _, _) => Type::Bool();
    saved_less_equal: Expr::Binary(Operation::LessEqual(), _, _, _) => Type::Bool();
    saved_greater: Expr::Binary(Operation::Greater(), _, _, _) => Type::Bool();
    saved_greater_equal: Expr::Binary(Operation::GreaterEqual(), _, _, _) => Type::Bool();
    saved_negate: Expr::Negate(ty, _) => ty;
    #[k::equation(owise)]
    saved_arithmetic: Expr::Binary(_, ty, _, _) => ty;
}
