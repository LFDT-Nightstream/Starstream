//! Resolved names at the Starstream and WIT boundary.

use crate::effect::EffectIdentity;
use crate::value_type::ValueType;
use k::builtin::{List, string};

k::sorts! { HostFunction; }

#[k::constructors(sort = HostFunction, result = k::KResult)]
pub enum Function {
    #[k::syntax("witFunction({namespace}, {package}, {interface}, {name})")]
    Wit {
        namespace: string::String,
        package: string::String,
        interface: string::String,
        name: string::String,
    },
}

k::sorts! { HostSignature; TypedHostImport; }

#[k::constructors(sort = HostSignature, result = k::KResult, internal)]
pub enum Signature {
    #[k::syntax("#runtimeSignature({function}, {parameters}, {result})")]
    Runtime {
        function: HostFunction,
        parameters: List<ValueType>,
        result: ValueType,
    },
    #[k::syntax("#witTypeSignature({interface}, {name}, {ty})")]
    Type {
        interface: string::String,
        name: string::String,
        ty: ValueType,
    },
    #[k::syntax("#witEffectSignature({effect}, {parameters}, {result})")]
    Effect {
        effect: EffectIdentity,
        parameters: List<ValueType>,
        result: ValueType,
    },
}

#[k::constructors(sort = TypedHostImport, result = k::KResult, internal)]
pub enum Import {
    #[k::syntax("#typedHostImport({local}, {signature})")]
    Import {
        local: string::String,
        signature: HostSignature,
    },
}
