//! Render values at the script invocation boundary.

use crate::host::{HostTarget, Target as HostTargetName};
use crate::image::{
    AggregateType, Integer, IntegerType, Members, RuntimeValue, Type, ValueData, ValueType,
    ValueTypes,
};
use k::builtin::{Bool, Int, List, list, string};
use starstream_typed_ast::host::Function as HostFunctionName;

#[k::function(total, internal)]
pub fn ReadingField(
    name: k::Term<string::String>,
    value: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(name, string::concat(":", value))
}

#[k::function(total, internal)]
pub fn BoolReading(value: k::Term<Bool>) -> k::Term<string::String>;

k::equations! {
    for BoolReading;
    yes: (true) => "true";
    no: (false) => "false";
}

#[k::function(total, internal)]
pub fn ScriptReading(
    name: k::Term<string::String>,
    value: k::Term<string::String>,
) -> k::Term<string::String> {
    ReadingField("script", ReadingField(name, value))
}

#[k::function(partial, internal)]
pub fn ReadableResult(ty: k::Term<ValueType>) -> k::Term<Bool>;

#[k::function(partial)]
fn ReadableMembers(types: k::Term<ValueTypes>) -> k::Term<Bool>;

k::equations! {
    for ReadableMembers;
    end: (Members::End()) => true;
    more: (Members::More(head, tail)) => ReadableResult(head) && ReadableMembers(tail);
}

k::equations! {
    for ReadableResult;
    unit: (AggregateType::Unit()) => true;
    boolean: (Type::Bool()) => true;
    tuple: (AggregateType::Tuple(types)) => ReadableMembers(types);
    #[k::equation(owise)]
    unsupported: (_) => false;
}

#[k::equation]
fn readable_integer(
    width: IntegerType,
    k::term![ReadableResult(width)]: k::Term<Bool>,
) -> k::Term<Bool> {
    true
}

#[k::function(partial, internal)]
pub fn ValueReading(
    ty: k::Term<ValueType>,
    value: k::Term<RuntimeValue>,
) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn WidthName(width: k::Term<IntegerType>) -> k::Term<string::String>;

k::equations! {
    for WidthName;
    use Integer::*;
    i8_name: (I8()) => "i8";
    i16_name: (I16()) => "i16";
    i32_name: (I32()) => "i32";
    i64_name: (I64()) => "i64";
    u8_name: (U8()) => "u8";
    u16_name: (U16()) => "u16";
    u32_name: (U32()) => "u32";
    u64_name: (U64()) => "u64";
}

#[k::equation]
fn integer_reading(
    width: IntegerType,
    value: Int,
    k::term![ValueReading(width, value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    ReadingField(WidthName(width), string::from_int(value))
}

#[k::equation]
fn boolean_reading(
    value: Bool,
    k::term![ValueReading(Type::Bool(), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    ReadingField("bool", BoolReading(value))
}

k::equations! {
    for ValueReading;
    unit_reading: (AggregateType::Unit(), ValueData::Unit()) => "unit";
    tuple_reading: (AggregateType::Tuple(types), ValueData::Tuple(values)) =>
        string::concat("tuple:[", string::concat(TupleReading(types, values, 0), "]"));
}

#[k::function(partial, internal)]
pub fn TupleReading(
    types: k::Term<ValueTypes>,
    values: k::Term<List<RuntimeValue>>,
    index: k::Term<Int>,
) -> k::Term<string::String>;

k::equations! {
    for TupleReading;
    last_tuple_reading: (Members::More(ty, Members::End()), values, index) =>
        ValueReading(ty, list::get(values, index));
    next_tuple_reading: (Members::More(ty, Members::More(next, rest)), values, index) =>
        string::concat(ValueReading(ty, list::get(values, index)),
            string::concat(",", TupleReading(Members::More(next, rest), values, index + 1)));
    empty_tuple_reading: (Members::End(), _, _) => "";
}
