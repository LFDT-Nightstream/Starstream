//! Checked UTXO storage and entry points.

use crate::call::DeclarationId;
use crate::value_type::ValueType;
use crate::{CheckedResult, TypedBody, TypedParameter};
use k::builtin::{List, string};

k::sorts! {
    TypedStorageField;
    TypedUtxoPart;
    TypedResourceMethod;
}

#[k::constructors(sort = TypedStorageField, result = k::KResult, internal)]
pub enum StorageField {
    #[k::syntax("#typedStorageField({name}, {ty})")]
    Field { name: string::String, ty: ValueType },
}

#[k::constructors(sort = TypedUtxoPart, result = k::KResult, internal)]
pub enum UtxoPart {
    #[k::syntax("#typedConstructor({name}, {parameters}, {body})")]
    Constructor {
        name: string::String,
        parameters: List<TypedParameter>,
        body: TypedBody,
    },
    #[k::syntax("#typedPrivateMethod({declaration}, {method})")]
    PrivateMethod {
        declaration: DeclarationId,
        method: TypedResourceMethod,
    },
    #[k::syntax("#typedPublicMethod({method})")]
    PublicMethod { method: TypedResourceMethod },
    #[k::syntax("#typedAbiImplementation({abi}, {methods}, {method_order})")]
    AbiImplementation {
        abi: DeclarationId,
        methods: List<TypedResourceMethod>,
        method_order: List<string::String>,
    },
}

#[k::constructors(sort = TypedResourceMethod, result = k::KResult, internal)]
pub enum ResourceMethod {
    #[k::syntax("#typedResourceMethod({name}, {parameters}, {result}, {body})")]
    Method {
        name: string::String,
        parameters: List<TypedParameter>,
        result: CheckedResult,
        body: TypedBody,
    },
}
