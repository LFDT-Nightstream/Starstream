//! Strip component encoding distinctions where the language compares structural data types.

use k::builtin::{List, list};
use crate::aggregate::{EnumVariant, Field, Payload, RecordField, Variant, VariantPayload};
use crate::value_type::{AggregateType, Members, Representation, ValueType, ValueTypes};

#[k::function(total, internal)]
pub fn StructuralType(ty: k::Term<ValueType>) -> k::Term<ValueType>;

#[k::function(total, internal)]
pub fn StructuralTypes(types: k::Term<List<ValueType>>) -> k::Term<List<ValueType>>;

#[k::function(total)]
fn StructuralMembers(members: k::Term<ValueTypes>) -> k::Term<ValueTypes>;

#[k::function(total)]
fn StructuralFields(fields: k::Term<List<RecordField>>) -> k::Term<List<RecordField>>;

#[k::function(total)]
fn StructuralVariants(variants: k::Term<List<EnumVariant>>) -> k::Term<List<EnumVariant>>;

#[k::function(total)]
fn StructuralPayload(payload: k::Term<VariantPayload>) -> k::Term<VariantPayload>;

k::equations! {
    for StructuralType;
    structural_tuple: (AggregateType::Tuple(members)) => AggregateType::Tuple(StructuralMembers(members));
    structural_record: (AggregateType::Record(fields)) => AggregateType::Record(StructuralFields(fields));
    structural_enum: (AggregateType::Enum(_, variants)) =>
        AggregateType::Enum(Representation::Variant(), StructuralVariants(variants));
    #[k::equation(owise)]
    leaf: (ty) => ty;
}

k::equations! {
    for StructuralTypes;
    no_types: ([]) => [];
    next_type: ([ty, rest @ ..]) => list::concat(list::item(StructuralType(ty)), StructuralTypes(rest));
}

k::equations! {
    for StructuralMembers;
    no_members: (Members::End()) => Members::End();
    next_member: (Members::More(head, rest)) => Members::More(StructuralType(head), StructuralMembers(rest));
}

k::equations! {
    for StructuralFields;
    no_fields: ([]) => [];
    next_field: ([Field::Named(name, ty), rest @ ..]) =>
        list::concat(list::item(Field::Named(name, StructuralType(ty))), StructuralFields(rest));
}

k::equations! {
    for StructuralVariants;
    no_variants: ([]) => [];
    next_variant: ([Variant::Case(name, payload), rest @ ..]) =>
        list::concat(list::item(Variant::Case(name, StructuralPayload(payload))), StructuralVariants(rest));
}

k::equations! {
    for StructuralPayload;
    no_payload: (Payload::Unit()) => Payload::Unit();
    tuple_payload: (Payload::Tuple(members)) => Payload::Tuple(StructuralMembers(members));
    record_payload: (Payload::Record(fields)) => Payload::Record(StructuralFields(fields));
}
