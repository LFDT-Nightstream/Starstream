//! Transport the common constructor source and the observed proof-entry values.

use crate::Request;
use k::builtin::{Bytes, Int, KSequence, List, bytes, string};

k::sorts! { ConstructorObservation; }

#[k::constructors(sort = ConstructorObservation, result = k::KResult, internal)]
pub enum Observation {
    #[k::syntax("#constructorIdentityObservation({name}, {identity}, {arguments})")]
    Case {
        name: string::String,
        identity: List<Int>,
        arguments: List<Int>,
    },
}

#[k::configuration]
pub struct ConstructorIdentity {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: Bytes,
    #[k::cell]
    pub observations: List<ConstructorObservation>,
}

impl ConstructorIdentity {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            observations: [],
        }
    }
}
