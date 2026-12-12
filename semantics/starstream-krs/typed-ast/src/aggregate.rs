//! Ordered fields and variants in a checked structural type.

use crate::TypedBody;
use crate::value_type::{ValueType, ValueTypes};
use k::builtin::{Int, List, string};

k::sorts! { RecordField; EnumVariant; VariantPayload; TypedVariantArm; TypedVariantBinding; }

#[k::constructors(sort = TypedVariantArm, result = k::KResult, internal)]
pub enum Arm {
    #[k::syntax("#typedVariantCase({index}, {bindings}, {body})")]
    Case {
        index: Int,
        bindings: List<TypedVariantBinding>,
        body: TypedBody,
    },
    #[k::syntax("#typedVariantDefault({body})")]
    Default { body: TypedBody },
}

#[k::constructors(sort = TypedVariantBinding, result = k::KResult, internal)]
pub enum Binding {
    #[k::syntax("#typedVariantFieldBinding({index}, {slot}, {ty})")]
    Field {
        index: Int,
        slot: Int,
        ty: ValueType,
    },
    #[k::syntax("#typedNestedVariant({index}, {ty}, {tag}, {bindings})")]
    NestedVariant {
        index: Int,
        ty: ValueType,
        tag: Int,
        bindings: List<TypedVariantBinding>,
    },
}

#[k::constructors(sort = RecordField, result = k::KResult, internal)]
pub enum Field {
    #[k::syntax("#recordField({name}, {ty})")]
    Named { name: string::String, ty: ValueType },
}

#[k::constructors(sort = EnumVariant, result = k::KResult, internal)]
pub enum Variant {
    #[k::syntax("#enumVariant({name}, {payload})")]
    Case {
        name: string::String,
        payload: VariantPayload,
    },
}

#[k::constructors(sort = VariantPayload, result = k::KResult, internal)]
pub enum Payload {
    #[k::syntax("#unitVariantPayload")]
    Unit(),
    #[k::syntax("#tupleVariantPayload({members})")]
    Tuple { members: ValueTypes },
    #[k::syntax("#recordVariantPayload({fields})")]
    Record { fields: List<RecordField> },
}
