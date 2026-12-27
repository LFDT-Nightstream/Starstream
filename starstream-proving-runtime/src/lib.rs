#[cfg(all(test, feature = "prover"))]
extern crate self as starstream_proving_runtime;

#[cfg(all(test, feature = "prover"))]
#[path = "../tests/common/mod.rs"]
mod common;

mod classify;
mod constructor_types;
mod coordinator_abi;
mod decoder;

#[cfg(feature = "prover")]
mod prover;
#[cfg(feature = "prover")]
pub use prover::*;

pub use classify::{
    TemplateBuildError, check_component, effect_hash_from_names, method_hash_from_name,
};
pub use coordinator_abi::coordination_script_identity;
pub use decoder::{AbsorbedBlock, BlockCodecError, decode_tagged_blocks};
pub use starstream_interleaving_spec::{
    ConstructorIdentity, EffectIdentity, EntryCall, EventIdentity, InputToken, InputUtxo,
    MethodHash, MethodSelector, OutputToken, OutputUtxo, ResourceArguments, ResourceHandle,
    ScriptIdentity, StarstreamValue, Step, StorageKind, TransactionStatement,
};
