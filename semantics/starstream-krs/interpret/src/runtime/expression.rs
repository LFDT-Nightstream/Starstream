//! Left-to-right operand evaluation across calls and host suspension.

use super::utxo::ReadField;
use super::{DestinationKind, Environment, Step, Target};
use crate::guest::Guest;
use crate::image::{
    Application, Arguments, EvaluatedValue, Evaluation, Expression, IntegerType, RuntimeValue,
    ValueData,
};
use crate::integer::{ApplyInteger, IntegerOperator};
use k::builtin::{Bool, Int, kequal, list, map};
use starstream_typed_ast::{Operation, TypedOperator};

k::sorts! { BinaryOperation; }

#[k::constructors(sort = BinaryOperation, result = k::KResult, internal)]
pub enum Binary {
    #[k::syntax("#equalPair")]
    Equal(),
    #[k::syntax("#booleanOrderPair({operator})")]
    BooleanOrder { operator: TypedOperator },
    #[k::syntax("#integerPair({operator}, {width})")]
    Integer {
        operator: IntegerOperator,
        width: IntegerType,
    },
}

#[k::function(partial, internal)]
pub fn EvaluatePair(
    op: k::Term<BinaryOperation>,
    lhs: k::Term<RuntimeValue>,
    rhs: k::Term<RuntimeValue>,
    checked: k::Term<Bool>,
) -> k::Term<Evaluation>;

#[k::function(partial)]
fn OrderBooleans(
    operator: k::Term<TypedOperator>,
    lhs: k::Term<Bool>,
    rhs: k::Term<Bool>,
) -> k::Term<Bool>;

k::equations! {
    for OrderBooleans;
    less_than: (Operation::Less(), lhs, rhs) => !lhs && rhs;
    less_than_or_equal: (Operation::LessEqual(), lhs, rhs) => !lhs || rhs;
    greater_than: (Operation::Greater(), lhs, rhs) => lhs && !rhs;
    greater_than_or_equal: (Operation::GreaterEqual(), lhs, rhs) => lhs || !rhs;
}

k::equations! {
    for EvaluatePair;
    equality: (Binary::Equal(), lhs, rhs, _) => EvaluatedValue::Value(kequal::eq(lhs, rhs));
}

#[k::equation]
fn evaluate_integer_op(
    operator: IntegerOperator,
    width: IntegerType,
    lhs: Int,
    rhs: Int,
    checked: Bool,
    k::term![EvaluatePair(
        Binary::Integer(operator, width),
        lhs,
        rhs,
        checked
    )]: k::Term<Evaluation>,
) -> k::Term<Evaluation> {
    ApplyInteger(operator, width, checked, lhs, rhs)
}

#[k::equation]
fn evaluate_boolean_order(
    operator: TypedOperator,
    lhs: Bool,
    rhs: Bool,
    k::term![EvaluatePair(Binary::BooleanOrder(operator), lhs, rhs, _)]: k::Term<Evaluation>,
) -> k::Term<Evaluation> {
    EvaluatedValue::Value(OrderBooleans(operator, lhs, rhs))
}

k::rules! {
    for Guest;
    use DestinationKind::{AppendOperand, ChooseResult, ExtractElement, ResolveRight};
    use Environment::Activation;
    use EvaluatedValue::Value;
    use Step::{Apply, Evaluate, Resolve};

    resolve_literal: {
        k: [Resolve(receiver, Expression::Constant(value), destination, activation), ..],
    } => { k: [Evaluate(receiver, Value(value), destination, activation), ..] };
    resolve_storage: {
        k: [Resolve(Target::Utxo(id), Expression::Load(field), destination, activation), ..], instances,
    } => { k: [Evaluate(Target::Utxo(id), Value(ReadField(map::get(instances, id), field)), destination, activation), ..] };
    resolve_argument: {
        k: [Resolve(receiver, Expression::Argument(index), destination, activation @ Activation(arguments, _)), ..],
        live_places,
    } => { k: [Evaluate(receiver, Value(super::place::CurrentValue(list::get(arguments, index), live_places)), destination, activation), ..] };
    resolve_local: {
        k: [Resolve(receiver, Expression::Local(slot), destination, activation @ Activation(_, locals)), ..],
        live_places,
    } => { k: [Evaluate(receiver, Value(super::place::CurrentValue(map::get(locals, slot), live_places)), destination, activation), ..] };
    resolve_equal: {
        k: [Resolve(receiver, Expression::Equal(lhs, rhs), destination, activation), ..],
    } => { k: [Resolve(receiver, lhs, ResolveRight(Binary::Equal(), rhs, destination), activation), ..] };
    resolve_boolean_order: {
        k: [Resolve(receiver, Expression::BooleanOrder(operator, lhs, rhs), destination, activation), ..],
    } => { k: [Resolve(receiver, lhs, ResolveRight(Binary::BooleanOrder(operator), rhs, destination), activation), ..] };
    resolve_integer_op: {
        k: [Resolve(receiver, Expression::IntegerOp(operator, width, lhs, rhs), destination, activation), ..],
    } => { k: [Resolve(receiver, lhs, ResolveRight(Binary::Integer(operator, width), rhs, destination), activation), ..] };
    resolve_right_operand: {
        k: [Evaluate(receiver, Value(lhs), ResolveRight(op, rhs, destination), activation), ..],
    } => { k: [Resolve(receiver, rhs, DestinationKind::EvaluatePair(op, lhs, destination), activation), ..] };
    finish_binary: {
        k: [Evaluate(receiver, Value(rhs), DestinationKind::EvaluatePair(op, lhs, destination), activation), ..], checked,
    } => { k: [Evaluate(receiver, EvaluatePair(op, lhs, rhs, checked), destination, activation), ..] };
    resolve_condition: {
        k: [Resolve(receiver, Expression::Choose(condition, yes, no), destination, activation), ..],
    } => { k: [Resolve(receiver, condition, ChooseResult(yes, no, destination), activation), ..] };
    resolve_true: {
        k: [Evaluate(receiver, Value(true), ChooseResult(yes, _, destination), activation), ..],
    } => { k: [Resolve(receiver, yes, destination, activation), ..] };
    resolve_false: {
        k: [Evaluate(receiver, Value(false), ChooseResult(_, no, destination), activation), ..],
    } => { k: [Resolve(receiver, no, destination, activation), ..] };
    resolve_element: {
        k: [Resolve(receiver, Expression::Element(tuple, index), destination, activation), ..],
    } => { k: [Resolve(receiver, tuple, ExtractElement(index, destination), activation), ..] };
    get_element: {
        k: [Evaluate(receiver, Value(ValueData::Tuple(values)), ExtractElement(index, destination), activation), ..],
    } => { k: [Evaluate(receiver, Value(list::get(values, index)), destination, activation), ..] };
    resolve_application: {
        k: [Resolve(receiver, Expression::Apply(operation, operands), destination, activation), ..],
    } => { k: [Apply(receiver, operation, operands, list::empty(), destination, activation), ..] };
    resolve_error: {
        k: [Resolve(receiver, Expression::Error(), _, _), ..],
    } => { k: [Step::SignalTrap(receiver, "explicit-error"), ..] };
    resolve_next_operand: {
        k: [Apply(receiver, operation, Arguments::Next(operand, rest), values, destination, activation), ..],
    } => {
        k: [Resolve(receiver, operand, AppendOperand(operation, rest, values, destination), activation), ..],
    };
    collect_operand: {
        k: [Evaluate(receiver, Value(value), AppendOperand(operation, rest, values, destination), activation), ..],
    } => {
        k: [Apply(receiver, operation, rest, list::concat(values, list::item(value)), destination, activation), ..],
    };
    finish_tuple: {
        k: [Apply(receiver, Application::Tuple(), Arguments::End(), values, destination, activation), ..],
    } => { k: [Evaluate(receiver, Value(ValueData::Tuple(values)), destination, activation), ..] };
    finish_record: {
        k: [Apply(receiver, Application::Record(), Arguments::End(), values, destination, activation), ..],
    } => { k: [Evaluate(receiver, Value(ValueData::Record(values)), destination, activation), ..] };
    #[k::requires(index >= 0 && index < list::size(fields))]
    read_record_field: {
        k: [Apply(receiver, Application::RecordField(index), Arguments::End(),
            [ValueData::Record(fields)], destination, activation), ..],
    } => { k: [Evaluate(receiver, Value(list::get(fields, index)), destination, activation), ..] };
    #[k::rule(owise)]
    invalid_record_read: {
        k: [Apply(receiver, Application::RecordField(_), Arguments::End(), _, _, _), ..],
    } => { k: [Step::SignalTrap(receiver, "invalid-record-field"), ..] };
}
