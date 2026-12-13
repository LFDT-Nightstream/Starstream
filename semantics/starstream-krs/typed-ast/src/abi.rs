//! Checked ABI signatures shared by resource declarations and backends.

use crate::{CheckedResult, TypedParameter};
use k::builtin::{List, string};

k::sorts! {
    TypedAbiMethod;
}

#[k::constructors(sort = TypedAbiMethod, result = k::KResult, internal)]
pub enum AbiMethod {
    #[k::syntax("#typedAbiMethod({name}, {parameters}, {result})")]
    Method {
        name: string::String,
        parameters: List<TypedParameter>,
        result: CheckedResult,
    },
}
