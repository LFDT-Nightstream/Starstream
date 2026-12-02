//! Evaluate resolved operands against an activation and its receiver's storage.

use crate::image::{
    Arguments, EvaluatedValue, Evaluation, Expression, Operand, Operands, RuntimeValue, ValueData,
};
use crate::integer::EvaluateInteger;
use k::builtin::{Bool, Int, List, Map, kequal, list, map, string};

#[k::function(partial, internal)]
pub fn ValueOf(
    operand: k::Term<Operand>,
    storage: k::Term<Map<string::String, Int>>,
    arguments: k::Term<List<RuntimeValue>>,
    locals: k::Term<Map<Int, RuntimeValue>>,
    checked: k::Term<Bool>,
) -> k::Term<Evaluation>;

#[k::function(total, internal)]
pub fn EvaluateEquality(lhs: k::Term<Evaluation>, rhs: k::Term<Evaluation>) -> k::Term<Evaluation>;

k::equations! {
    for EvaluateEquality;
    use EvaluatedValue::*;
    equality: (Value(lhs), Value(rhs)) => Value(kequal::eq(lhs, rhs));
    equality_left_trap: (Trap(), _) => Trap();
    equality_right_trap: (Value(_), Trap()) => Trap();
}

k::equations! {
    for ValueOf;
    use Expression::*;
    use EvaluatedValue::Value;
    literal: (Constant(value), _, _, _, _) => Value(value);
    field: (Load(field), storage, _, _, _) => Value(map::get(storage, field));
    argument_at_slot: (Argument(index), _, arguments, _, _) => Value(list::get(arguments, index));
    local_at_slot: (Local(slot), _, _, locals, _) => Value(map::get(locals, slot));
    tuple_value: (Tuple(members), storage, arguments, locals, checked) =>
        EvaluateTuple(members, list::empty(), storage, arguments, locals, checked);
    tuple_element: (Element(tuple, index), storage, arguments, locals, checked) =>
        SelectElement(ValueOf(tuple, storage, arguments, locals, checked), index);
    equality_operands: (Equal(lhs, rhs), storage, arguments, locals, checked) =>
        EvaluateEquality(ValueOf(lhs, storage, arguments, locals, checked),
            ValueOf(rhs, storage, arguments, locals, checked));
    integer_operation: (IntegerOp(operator, width, lhs, rhs), storage, arguments, locals, checked) =>
        EvaluateInteger(operator, width, checked, ValueOf(lhs, storage, arguments, locals, checked),
            ValueOf(rhs, storage, arguments, locals, checked));
}

#[k::function(partial, internal)]
pub fn SelectElement(tuple: k::Term<Evaluation>, index: k::Term<Int>) -> k::Term<Evaluation>;

#[k::function(partial, internal)]
pub fn EvaluateTuple(
    members: k::Term<Operands>,
    values: k::Term<List<RuntimeValue>>,
    storage: k::Term<Map<string::String, Int>>,
    arguments: k::Term<List<RuntimeValue>>,
    locals: k::Term<Map<Int, RuntimeValue>>,
    checked: k::Term<Bool>,
) -> k::Term<Evaluation>;

#[k::function(partial, internal)]
pub fn AppendTupleElement(
    element: k::Term<Evaluation>,
    rest: k::Term<Operands>,
    values: k::Term<List<RuntimeValue>>,
    storage: k::Term<Map<string::String, Int>>,
    arguments: k::Term<List<RuntimeValue>>,
    locals: k::Term<Map<Int, RuntimeValue>>,
    checked: k::Term<Bool>,
) -> k::Term<Evaluation>;

k::equations! {
    for SelectElement;
    element_at_index: (EvaluatedValue::Value(ValueData::Tuple(members)), index) =>
        EvaluatedValue::Value(list::get(members, index));
    leave_element_trap: (EvaluatedValue::Trap(), _) => EvaluatedValue::Trap();
}

k::equations! {
    for EvaluateTuple;
    evaluate_tuple_member: (Arguments::Next(member, rest), values, storage, arguments, locals, checked) =>
        AppendTupleElement(ValueOf(member, storage, arguments, locals, checked),
            rest, values, storage, arguments, locals, checked);
    tuple_ready: (Arguments::End(), values, _, _, _, _) => EvaluatedValue::Value(ValueData::Tuple(values));
}

k::equations! {
    for AppendTupleElement;
    append_tuple_member: (EvaluatedValue::Value(value), rest, values, storage, arguments, locals, checked) =>
        EvaluateTuple(rest, list::concat(values, list::item(value)), storage, arguments, locals, checked);
    trap_in_tuple_member: (EvaluatedValue::Trap(), _, _, _, _, _, _) => EvaluatedValue::Trap();
}
