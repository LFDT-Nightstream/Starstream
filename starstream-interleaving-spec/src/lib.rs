pub mod events;
pub mod interleaver;
#[cfg(feature = "lean")]
pub mod lean;
#[cfg(feature = "quint")]
pub mod quint;
pub mod trace;

#[cfg(feature = "quint")]
pub use quint::{QuintError, QuintVerifier, VerificationFailure};
pub use trace::{
    ConstructorIdentity, EffectHash, EffectIdentity, EntryCall, EventIdentity, InputToken,
    InputUtxo, MethodHash, MethodSelector, Out, OutputToken, OutputUtxo, ResourceArguments,
    ResourceHandle, ScriptIdentity, StarstreamValue, Step, StorageKind, Trace,
    TransactionStatement,
};

// this needs to match neo_wasm's event commitment block size
// (but this crate does not depend on neo_wasm)
pub const BLOCK_SIZE: usize = 8;

/// The proof system's field modulus, 2^64 - 59.
pub const FIELD_MODULUS: u64 = 0xffff_ffff_ffff_ffc5;

/// Number of words in a method identity.
///
/// Right now this is sha256 split into 8 (32bit) limbs for exact
/// representation (the field can't represent full 64 bits)
///
/// A further optimization could be a more compact encoding, or dropping two
/// bits
pub const METHOD_WORDS: usize = 8;
