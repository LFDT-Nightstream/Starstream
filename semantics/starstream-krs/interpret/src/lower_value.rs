//! Lower value blocks into code that stores their ordinary result in the activation.

use crate::image::{Application, Arguments, Code, Expression, Instruction, Operand, OperandApplication, Operands, ValueData, ValueType, VariantBranch};
use crate::integer::Operator;
use crate::lower::{LowerAt, LowerContext, LowerTypedOperation, Exit, AfterPrelude, BodyYields};
use k::builtin::{Bool, Int, List, list};
use starstream_syntax::{IntegerType, PrimitiveType, Type};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::aggregate::{EnumVariant, Field, Payload, RecordField, Variant};
use starstream_typed_ast::value_type::{AggregateType, Members, ValueTypes};
use starstream_typed_ast::{Expr, Operation, TypedBody, TypedExpression, TypedOperator};
use starstream_typed_ast::host::HostFunction;

k::sorts! { Preparation; ValuePlan; OperandPlan; ValueUse; }

#[k::constructors(sort = Preparation, result = k::KResult, internal)]
pub enum Prepare {
    #[k::syntax("#valueReady")]
    Ready(),
    #[k::syntax("#saveOperand({slot}, {operand})")]
    Save { slot: Int, operand: Operand },
    #[k::syntax("#compileValueBody({body}, {slot}, {site})")]
    Block { body: TypedBody, slot: Int, site: Int },
    #[k::syntax("#prepareChoice({condition}, {yes}, {no})")]
    Choice { condition: Operand, yes: Preparation, no: Preparation },
    #[k::syntax("#prepareSequence({first}, {second})")]
    Sequence { first: Preparation, second: Preparation },
}

#[k::constructors(sort = ValuePlan, result = k::KResult, internal)]
pub enum Value {
    #[k::syntax("#preparedValue({operand}, {preparation})")]
    Plan { operand: Operand, preparation: Preparation },
}

#[k::constructors(sort = OperandPlan, result = k::KResult, internal)]
pub enum Values {
    #[k::syntax("#preparedOperands({operands}, {preparation})")]
    Plan { operands: Operands, preparation: Preparation },
}

#[k::constructors(sort = ValueUse, result = k::KResult, internal)]
pub enum Use {
    #[k::syntax("#useCapturedPlace({slot}, {next})")]
    Capture { slot: Int, next: Code },
    #[k::syntax("#useLocal({slot}, {next})")]
    Local { slot: Int, next: Code },
    #[k::syntax("#useStorage({field}, {next})")]
    Storage { field: k::builtin::string::String, next: Code },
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
pub fn LoweringPlanValue(value: k::Term<TypedExpression>, site: k::Term<Int>) -> k::Term<ValuePlan>;

pub use LoweringPlanValue as PlanValue;

#[k::function(partial, internal)]
pub fn PlanValues(values: k::Term<List<TypedExpression>>, site: k::Term<Int>) -> k::Term<OperandPlan>;

#[k::function(partial, internal)]
pub fn Prepend(value: k::Term<ValuePlan>, following: k::Term<OperandPlan>, site: k::Term<Int>) -> k::Term<OperandPlan>;

#[k::function(partial, internal)]
pub fn ApplicationValue(operation: k::Term<OperandApplication>, values: k::Term<OperandPlan>) -> k::Term<ValuePlan>;

k::equations! {
    for PlanValues;
    no_values: ([], _) => Values::Plan(Arguments::End(), Prepare::Ready());
    more_values: ([value, rest @ ..], site) =>
        Prepend(PlanValue(value, Child(site, 1)), PlanValues(rest, Child(site, 2)), Child(site, 1));
}

/// Plans an operand that a method receiver, token holder or ABI probe borrows, leaving its local in place.
#[k::function(partial)]
fn PlanBorrowed(value: k::Term<TypedExpression>, site: k::Term<Int>) -> k::Term<ValuePlan>;

k::equations! {
    for PlanBorrowed;
    borrow_value_local: (Expr::ValueLocal(slot, _), _) => Value::Plan(Expression::Local(slot), Prepare::Ready());
    borrow_resource_local: (Expr::ResourceLocal(slot, _), _) => Value::Plan(Expression::Local(slot), Prepare::Ready());
    borrow_value_argument: (Expr::ValueArgument(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    borrow_resource_argument: (Expr::ResourceArgument(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    borrow_narrowed_abi: (Expr::NarrowedAbi(value, _), site) => PlanBorrowed(value, Child(site, 1));
    borrow_disclosed: (Expr::Disclose(value), site) => PlanBorrowed(value, Child(site, 1));
    borrow_upcast: (Expr::ResourceUpcast(value, _), site) => PlanBorrowed(value, Child(site, 1));
    borrow_tuple_element: (Expr::TupleElement(tuple, index, _), site) => TupleElement(PlanBorrowed(tuple, Child(site, 1)), index);
    borrow_record_field: (Expr::RecordField(receiver, field, _), site) =>
        ApplicationValue(Application::RecordField(field), PlanBorrowedHead([receiver], Child(site, 1)));
    #[k::equation(owise)]
    borrow_other: (value, site) => PlanValue(value, site);
}

#[k::function(partial)]
fn PlanBorrowedHead(values: k::Term<List<TypedExpression>>, site: k::Term<Int>) -> k::Term<OperandPlan>;

k::equations! {
    for PlanBorrowedHead;
    borrowed_head: ([value, rest @ ..], site) =>
        Prepend(PlanBorrowed(value, Child(site, 1)), PlanValues(rest, Child(site, 2)), Child(site, 1));
}

/// Whether a value of this type holds a UTXO or token handle, also nested in a tuple, record or enum.
#[k::function(total, internal)]
pub fn HoldsHandles(ty: k::Term<ValueType>) -> k::Term<Bool>;

k::equations! {
    for HoldsHandles;
    resource_handle: (AggregateType::Resource(_)) => true;
    abi_handle: (AggregateType::Abi(_)) => true;
    utxo_handle: (AggregateType::AnyUtxo()) => true;
    token_handle: (AggregateType::AnyToken()) => true;
    concrete_token_handle: (AggregateType::ConcreteToken(_)) => true;
    tuple_handles: (AggregateType::Tuple(members)) => MembersHoldHandles(members);
    record_handles: (AggregateType::Record(fields)) => FieldsHoldHandles(fields);
    enum_handles: (AggregateType::Enum(_, variants)) => VariantsHoldHandles(variants);
    #[k::equation(owise)]
    not_a_handle: (_) => false;
}

#[k::function(total)]
fn MembersHoldHandles(members: k::Term<ValueTypes>) -> k::Term<Bool>;

k::equations! {
    for MembersHoldHandles;
    member_handles: (Members::More(head, rest)) => HoldsHandles(head) || MembersHoldHandles(rest);
    no_member_handles: (Members::End()) => false;
}

#[k::function(total)]
fn FieldsHoldHandles(fields: k::Term<List<RecordField>>) -> k::Term<Bool>;

k::equations! {
    for FieldsHoldHandles;
    field_handles: ([Field::Named(_, ty), rest @ ..]) => HoldsHandles(ty) || FieldsHoldHandles(rest);
    no_field_handles: ([]) => false;
}

#[k::function(total)]
fn VariantsHoldHandles(variants: k::Term<List<EnumVariant>>) -> k::Term<Bool>;

k::equations! {
    for VariantsHoldHandles;
    unit_variant_handles: ([Variant::Case(_, Payload::Unit()), rest @ ..]) => VariantsHoldHandles(rest);
    tuple_variant_handles: ([Variant::Case(_, Payload::Tuple(members)), rest @ ..]) =>
        MembersHoldHandles(members) || VariantsHoldHandles(rest);
    record_variant_handles: ([Variant::Case(_, Payload::Record(fields)), rest @ ..]) =>
        FieldsHoldHandles(fields) || VariantsHoldHandles(rest);
    no_variant_handles: ([]) => false;
}

/// Whether `value` reads a local or argument, or a tuple element or record field of one.
#[k::function(total)]
fn IsPlace(value: k::Term<TypedExpression>) -> k::Term<Bool>;

k::equations! {
    for IsPlace;
    value_local_place: (Expr::ValueLocal(_, _)) => true;
    value_argument_place: (Expr::ValueArgument(_, _)) => true;
    tuple_element_place: (Expr::TupleElement(tuple, _, _)) => IsPlace(tuple);
    record_field_place: (Expr::RecordField(receiver, _, _)) => IsPlace(receiver);
    #[k::equation(owise)]
    not_a_place: (_) => false;
}

/// Moves the value at `path` out of the place `value` reads.
#[k::function(partial)]
fn MovePath(value: k::Term<TypedExpression>, path: k::Term<List<Int>>) -> k::Term<Operand>;

k::equations! {
    for MovePath;
    move_local_path: (Expr::ValueLocal(slot, _), path) => Expression::MoveLocalPath(slot, path);
    move_argument_path: (Expr::ValueArgument(slot, _), path) => Expression::MoveArgumentPath(slot, path);
    move_tuple_element_path: (Expr::TupleElement(tuple, index, _), path) => MovePath(tuple, list::concat(list::item(index), path));
    move_record_field_path: (Expr::RecordField(receiver, field, _), path) =>
        MovePath(receiver, list::concat(list::item(field), path));
}

k::equations! {
    for Prepend;
    no_later_preparation: (Value::Plan(value, before), Values::Plan(rest, Prepare::Ready()), _) =>
        Values::Plan(Arguments::Next(value, rest), before);
    #[k::equation(owise)]
    save_before_later_preparation: (Value::Plan(value, before), Values::Plan(rest, after), site) =>
        Values::Plan(Arguments::Next(Expression::Local(Temporary(site)), rest),
            Sequence(before, Sequence(Prepare::Save(Temporary(site), value), after)));
}

k::equations! {
    for ApplicationValue;
    apply_values: (operation, Values::Plan(operands, preparation)) =>
        Value::Plan(Expression::Apply(operation, operands), preparation);
}

#[k::function(partial)]
fn Choose(condition: k::Term<ValuePlan>, yes: k::Term<ValuePlan>, no: k::Term<ValuePlan>, site: k::Term<Int>) -> k::Term<ValuePlan>;

k::equations! {
    for Choose;
    direct_choice: (Value::Plan(condition, before), Value::Plan(yes, Prepare::Ready()), Value::Plan(no, Prepare::Ready()), _) =>
        Value::Plan(Expression::Choose(condition, yes, no), before);
    #[k::equation(owise)]
    prepared_choice: (Value::Plan(condition, before), Value::Plan(yes, yes_preparation), Value::Plan(no, no_preparation), site) =>
        Value::Plan(Expression::Local(Temporary(site)),
            Sequence(before, Prepare::Choice(condition,
                Sequence(yes_preparation, Prepare::Save(Temporary(site), yes)),
                Sequence(no_preparation, Prepare::Save(Temporary(site), no)))));
}

#[k::function(partial)]
fn TupleElement(value: k::Term<ValuePlan>, index: k::Term<Int>) -> k::Term<ValuePlan>;

k::equations! {
    for TupleElement;
    project_prepared_tuple: (Value::Plan(value, preparation), index) =>
        Value::Plan(Expression::Element(value, index), preparation);
}

#[k::function(partial)]
fn BinaryValue(operation: k::Term<TypedOperator>, ty: k::Term<PrimitiveType>, args: k::Term<OperandPlan>) -> k::Term<ValuePlan>;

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
    op: TypedOperator, width: IntegerType, left: Operand, right: Operand, preparation: Preparation,
    k::term![BinaryValue(op, width, Values::Plan(Arguments::Next(left, Arguments::Next(right, Arguments::End())), preparation))]: k::Term<ValuePlan>,
) -> k::Term<ValuePlan> {
    Value::Plan(Expression::IntegerOp(LowerTypedOperation(op), width, left, right), preparation)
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
    #[k::requires(!HoldsHandles(ty))]
    value_local: (Expr::ValueLocal(slot, ty), _) => Value::Plan(Expression::Local(slot), Prepare::Ready());
    #[k::requires(HoldsHandles(ty))]
    move_value_local: (Expr::ValueLocal(slot, ty), _) => Value::Plan(Expression::MoveLocal(slot), Prepare::Ready());
    resource_local: (Expr::ResourceLocal(slot, _), _) => Value::Plan(Expression::MoveLocal(slot), Prepare::Ready());
    argument: (Expr::Argument(slot, _), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    #[k::requires(!HoldsHandles(ty))]
    value_argument: (Expr::ValueArgument(slot, ty), _) => Value::Plan(Expression::Argument(slot), Prepare::Ready());
    #[k::requires(HoldsHandles(ty))]
    move_value_argument: (Expr::ValueArgument(slot, ty), _) => Value::Plan(Expression::MoveArgument(slot), Prepare::Ready());
    resource_argument: (Expr::ResourceArgument(slot, _), _) => Value::Plan(Expression::MoveArgument(slot), Prepare::Ready());
    disclosed: (Expr::Disclose(value), site) => PlanValue(value, Child(site, 1));
    upcast: (Expr::ResourceUpcast(value, _), site) => PlanValue(value, Child(site, 1));
    // A successful source ABI probe presents the original UTXO through a typed view.
    narrowed_abi: (Expr::NarrowedAbi(value, _), site) => PlanValue(value, Child(site, 1));
    record: (Expr::Record(fields, _), site) => ApplicationValue(Application::Record(), PlanValues(fields, Child(site, 1)));
    #[k::requires(!HoldsHandles(ty) || !IsPlace(receiver))]
    record_field: (Expr::RecordField(receiver, field, ty), site) =>
        ApplicationValue(Application::RecordField(field), PlanBorrowedHead([receiver], Child(site, 1)));
    #[k::requires(HoldsHandles(ty) && IsPlace(receiver))]
    move_record_field: (Expr::RecordField(receiver, field, ty), _) =>
        Value::Plan(MovePath(receiver, list::item(field)), Prepare::Ready());
    tuple: (Expr::Tuple(members, _), site) => ApplicationValue(Application::Tuple(), PlanValues(members, Child(site, 1)));
    #[k::requires(!HoldsHandles(ty) || !IsPlace(tuple))]
    tuple_element: (Expr::TupleElement(tuple, index, ty), site) => TupleElement(PlanBorrowed(tuple, Child(site, 1)), index);
    #[k::requires(HoldsHandles(ty) && IsPlace(tuple))]
    move_tuple_element: (Expr::TupleElement(tuple, index, ty), _) =>
        Value::Plan(MovePath(tuple, list::item(index)), Prepare::Ready());
    variant: (Expr::Variant(index, fields, _), site) => ApplicationValue(Application::Variant(index), PlanValues(fields, Child(site, 1)));
    call: (Expr::Call(callee, arguments, result, _), site) =>
        ApplicationValue(Application::Call(callee, result), PlanValues(arguments, Child(site, 1)));
    burn: (Expr::MethodCall(receiver, callee @ Callee::TokenBurn(_), arguments, result, _), site) =>
        ApplicationValue(Application::Call(callee, result),
            Prepend(PlanValue(receiver, Child(site, 1)), PlanValues(arguments, Child(site, 2)), Child(site, 1)));
    token_transfer: (Expr::MethodCall(receiver, callee @ Callee::TokenOperation(_), arguments, result, _), site) =>
        ApplicationValue(Application::Call(callee, result),
            Prepend(PlanBorrowed(receiver, Child(site, 1)), PlanBorrowedHead(arguments, Child(site, 2)), Child(site, 1)));
    #[k::equation(owise)]
    method: (Expr::MethodCall(receiver, callee, arguments, result, _), site) =>
        ApplicationValue(Application::Call(callee, result),
            Prepend(PlanBorrowed(receiver, Child(site, 1)), PlanValues(arguments, Child(site, 2)), Child(site, 1)));
    abi_probe: (Expr::HasAbi(receiver, methods), site) =>
        ApplicationValue(Application::HasAbi(methods), PlanBorrowedHead([receiver], Child(site, 1)));
    conditional: (Expr::If(condition, yes, no, _), site) =>
        Choose(PlanValue(condition, Child(site, 1)), PlanValue(yes, Child(site, 2)), PlanValue(no, Child(site, 3)), site);
    emit: (Expr::Emit(event, arguments), site) =>
        ApplicationValue(Application::Emit(event), PlanValues(arguments, Child(site, 1)));
    raise: (Expr::Raise(effect, arguments, result), site) =>
        ApplicationValue(Application::Raise(effect, result), PlanValues(arguments, Child(site, 1)));
    binary: (Expr::Binary(op, ty, left, right), site) =>
        BinaryValue(op, ty, PlanValues([left, right], Child(site, 1)));
    negate: (Expr::Negate(width, value), site) => Negate(width, PlanValue(value, Child(site, 1)));
}

#[k::function(partial, internal)]
pub fn UseValue(plan: k::Term<ValuePlan>, target: k::Term<ValueUse>, result: k::Term<ValueType>, scope: k::Term<LowerContext>) -> k::Term<Code>;

#[k::function(partial)]
fn UseOperand(value: k::Term<Operand>, target: k::Term<ValueUse>) -> k::Term<Code>;

k::equations! {
    for UseValue;
    execute_prepared_value: (Value::Plan(value, preparation), target, result, scope) =>
        EmitPreparation(preparation, UseOperand(value, target), result, scope);
}

k::equations! {
    for UseOperand;
    assign: (value, Use::Local(slot, next)) => Instruction::SetLocal(slot, value, next);
    store_capture: (value, Use::Capture(slot, next)) => Instruction::SetCapture(slot, value, next);
    store: (value, Use::Storage(field, next)) => Instruction::Store(field, value, next);
    discard: (value, Use::Ignore(next)) => Instruction::Discard(value, next);
    return_value: (value, Use::Return(ty)) => Instruction::Return(ty, value);
    branch: (value, Use::Branch(yes, no)) => Instruction::Branch(value, yes, no);
    choose_variant: (value, Use::Match(arms)) => Instruction::MatchVariant(value, arms);
}

#[k::function(partial, internal)]
pub fn EmitPreparation(preparation: k::Term<Preparation>, next: k::Term<Code>, result: k::Term<ValueType>, scope: k::Term<LowerContext>) -> k::Term<Code>;

k::equations! {
    for EmitPreparation;
    ready: (Prepare::Ready(), next, _, _) => next;
    save: (Prepare::Save(slot, value), next, _, _) => Instruction::SetLocal(slot, value, next);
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
    save_yields: (Prepare::Save(_, _)) => 0;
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
