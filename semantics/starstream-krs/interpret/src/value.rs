//! Shape checks and zero initialization for guest values at typed boundaries.

use crate::image::{AggregateType, Members, RuntimeValue, ValueData, ValueType, ValueTypes};
use k::builtin::{Bool, Int, List, bool, list};
use starstream_syntax::{IntegerType, Type};
use starstream_typed_ast::aggregate::{EnumVariant, Field, Payload, RecordField, Variant};
use starstream_typed_ast::integer_bounds::{Minimum, Modulus};

#[k::function(partial, internal)]
pub fn ValueMatchesType(ty: k::Term<ValueType>, value: k::Term<RuntimeValue>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn TupleMatchesType(
    types: k::Term<ValueTypes>,
    values: k::Term<List<RuntimeValue>>,
    index: k::Term<Int>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn RecordMatchesType(
    fields: k::Term<List<RecordField>>,
    values: k::Term<List<RuntimeValue>>,
    index: k::Term<Int>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn FieldMatchesType(field: k::Term<RecordField>, value: k::Term<RuntimeValue>)
-> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn VariantMatchesType(
    variant: k::Term<EnumVariant>,
    values: k::Term<List<RuntimeValue>>,
) -> k::Term<Bool>;

#[k::equation]
fn integer_in_range(
    width: IntegerType,
    value: Int,
    k::term![ValueMatchesType(width, value)]: k::Term<Bool>,
) -> k::Term<Bool> {
    bool::and(
        value >= Minimum(width),
        value < Minimum(width) + Modulus(width),
    )
}

k::equations! {
    for ValueMatchesType;
    matching_unit: (AggregateType::Unit(), ValueData::Unit()) => true;
    matching_true: (Type::Bool(), true) => true;
    matching_false: (Type::Bool(), false) => true;
    matching_tuple: (AggregateType::Tuple(types), ValueData::Tuple(values)) => TupleMatchesType(types, values, 0);
    #[k::requires(list::size(fields) == list::size(values))]
    matching_record: (AggregateType::Record(fields), ValueData::Record(values)) => RecordMatchesType(fields, values, 0);
    #[k::requires(index >= 0 && index < list::size(variants))]
    matching_variant: (AggregateType::Enum(_, variants), ValueData::Variant(index, values)) =>
        VariantMatchesType(list::get(variants, index), values);
    #[k::equation(owise)]
    wrong_value_type: (_, _) => false;
}

k::equations! {
    for VariantMatchesType;
    unit_payload: (Variant::Case(_, Payload::Unit()), values) => list::size(values) == 0;
    tuple_payload: (Variant::Case(_, Payload::Tuple(types)), values) => TupleMatchesType(types, values, 0);
    #[k::requires(list::size(fields) == list::size(values))]
    named_payload: (Variant::Case(_, Payload::Record(fields)), values) => RecordMatchesType(fields, values, 0);
    #[k::requires(list::size(fields) != list::size(values))]
    wrong_named_arity: (Variant::Case(_, Payload::Record(fields)), values) => false;
}

k::equations! {
    for TupleMatchesType;
    #[k::requires(index < list::size(values))]
    tuple_member: (Members::More(ty, rest), values, index) =>
        bool::and(ValueMatchesType(ty, list::get(values, index)), TupleMatchesType(rest, values, index + 1));
    #[k::requires(index == list::size(values))]
    missing_tuple_member: (Members::More(_, _), values, index) => false;
    all_tuple_members: (Members::End(), values, index) => index == list::size(values);
}

k::equations! {
    for RecordMatchesType;
    #[k::requires(index < list::size(fields) && index < list::size(values))]
    record_field: (fields, values, index) =>
        bool::and(FieldMatchesType(list::get(fields, index), list::get(values, index)), RecordMatchesType(fields, values, index + 1));
    #[k::requires(index == list::size(fields) && index == list::size(values))]
    all_record_fields: (fields, values, index) => true;
}

k::equations! {
    for FieldMatchesType;
    named_field_type: (Field::Named(_, ty), value) => ValueMatchesType(ty, value);
}

#[k::function(partial, internal)]
pub fn ZeroValue(ty: k::Term<ValueType>) -> k::Term<RuntimeValue>;

#[k::function(partial, internal)]
pub fn ZeroTupleMembers(types: k::Term<ValueTypes>) -> k::Term<List<RuntimeValue>>;

#[k::function(partial, internal)]
pub fn ZeroRecordFields(
    fields: k::Term<List<RecordField>>,
    index: k::Term<Int>,
) -> k::Term<List<RuntimeValue>>;

#[k::function(partial, internal)]
pub fn ZeroRecordField(field: k::Term<RecordField>) -> k::Term<RuntimeValue>;

#[k::function(partial)]
fn ZeroVariantFields(variant: k::Term<EnumVariant>) -> k::Term<List<RuntimeValue>>;

#[k::equation]
fn zero_integer(
    _width: IntegerType,
    k::term![ZeroValue(_width)]: k::Term<RuntimeValue>,
) -> k::Term<RuntimeValue> {
    0
}

k::equations! {
    for ZeroValue;
    zero_unit: (AggregateType::Unit()) => ValueData::Unit();
    zero_bool: (Type::Bool()) => false;
    zero_tuple: (AggregateType::Tuple(types)) => ValueData::Tuple(ZeroTupleMembers(types));
    zero_record: (AggregateType::Record(fields)) => ValueData::Record(ZeroRecordFields(fields, 0));
    #[k::requires(list::size(variants) > 0)]
    zero_enum: (AggregateType::Enum(_, variants)) =>
        ValueData::Variant(0, ZeroVariantFields(list::get(variants, 0)));
}

k::equations! {
    for ZeroVariantFields;
    zero_unit_variant: (Variant::Case(_, Payload::Unit())) => list::empty();
    zero_tuple_variant: (Variant::Case(_, Payload::Tuple(types))) => ZeroTupleMembers(types);
    zero_record_variant: (Variant::Case(_, Payload::Record(fields))) => ZeroRecordFields(fields, 0);
}

k::equations! {
    for ZeroTupleMembers;
    zero_tuple_member: (Members::More(ty, rest)) => list::concat(list::item(ZeroValue(ty)), ZeroTupleMembers(rest));
    no_tuple_members: (Members::End()) => list::empty();
}

k::equations! {
    for ZeroRecordFields;
    #[k::requires(index < list::size(fields))]
    zero_next_record_field: (fields, index) =>
        list::concat(list::item(ZeroRecordField(list::get(fields, index))), ZeroRecordFields(fields, index + 1));
    #[k::requires(index == list::size(fields))]
    no_record_fields: (fields, index) => list::empty();
}

k::equations! {
    for ZeroRecordField;
    zero_named_field: (Field::Named(_, ty)) => ZeroValue(ty);
}
