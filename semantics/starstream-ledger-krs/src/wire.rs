//! Convert the CBOR transaction-reference fields to and from ledger references.

use crate::reference::{ReferenceError, ValidIndex};
use crate::{OutputRef, Reference};
use k::builtin::{Bool, Bytes, Int, KSequence, bytes, kequal, string};

k::sorts! {
    WireDigest;
    ReferenceRequest: k::KItem;
    ReferenceResult;
}

#[k::constructors(sort = WireDigest, result = k::KResult)]
pub enum Field {
    #[k::syntax("nullDigest")]
    Null(),
    #[k::syntax("multihash({payload})")]
    Multihash { payload: Bytes },
}

#[k::constructors(sort = ReferenceRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("decodeReference({transaction}, {index})")]
    Decode { transaction: WireDigest, index: Int },
    #[k::syntax("encodeReference({reference})")]
    Encode { reference: OutputRef },
}

#[k::constructors(sort = ReferenceResult, result = k::KResult, internal)]
pub enum Wire {
    #[k::syntax("#referenceConversionPending")]
    Pending(),
    #[k::syntax("#decodedReference({reference})")]
    Decoded { reference: OutputRef },
    #[k::syntax("#encodedReference({transaction}, {index})")]
    Encoded { transaction: WireDigest, index: Int },
    #[k::syntax("#referenceConversionRejected({reason})")]
    Refused { reason: string::String },
}

#[k::configuration]
pub struct ReferenceCodec {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: ReferenceResult,
}

impl ReferenceCodec {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] request: ReferenceRequest) -> Self {
        Self {
            k: k::k![request],
            result: Wire::Pending(),
        }
    }
}

#[k::function(total)]
fn Sha256Header() -> k::Term<Bytes> {
    k::bytes!(b"\x12\x20")
}

#[k::function(partial)]
fn CanonicalMultihash(payload: k::Term<Bytes>) -> k::Term<Bool> {
    if bytes::length(payload) == 34 {
        kequal::eq(bytes::substr(payload, 0, 2), Sha256Header())
    } else {
        false
    }
}

#[k::function(total)]
fn EncodeValidatedReference(reference: k::Term<OutputRef>) -> k::Term<ReferenceResult>;

k::equations! {
    for EncodeValidatedReference;
    encode_genesis: (Reference::Genesis(index)) => Wire::Encoded(Field::Null(), index);
    encode_transaction: (Reference::Transaction(digest, index)) =>
        Wire::Encoded(Field::Multihash(bytes::concat(Sha256Header(), digest)), index);
}

k::rules! {
    for ReferenceCodec;

    #[k::requires(ValidIndex(index))]
    decode_genesis: {
        k: [Request::Decode(Field::Null(), index)], result: _,
    } => { k: [], result: Wire::Decoded(Reference::Genesis(index)) };

    #[k::requires(ValidIndex(index) && CanonicalMultihash(payload))]
    decode_transaction: {
        k: [Request::Decode(Field::Multihash(payload), index)], result: _,
    } => { k: [], result: Wire::Decoded(Reference::Transaction(bytes::substr(payload, 2, 34), index)) };

    #[k::requires(!CanonicalMultihash(payload))]
    refuse_multihash: {
        k: [Request::Decode(Field::Multihash(payload), _)], result: _,
    } => { k: [], result: Wire::Refused("invalid-transaction-multihash") };

    #[k::requires(!ValidIndex(index))]
    refuse_genesis_index: {
        k: [Request::Decode(Field::Null(), index)], result: _,
    } => { k: [], result: Wire::Refused("invalid-output-index") };

    #[k::requires(CanonicalMultihash(payload) && !ValidIndex(index))]
    refuse_transaction_index: {
        k: [Request::Decode(Field::Multihash(payload), index)], result: _,
    } => { k: [], result: Wire::Refused("invalid-output-index") };

    #[k::requires(string::eq(ReferenceError(reference), ""))]
    encode_reference: {
        k: [Request::Encode(reference)], result: _,
    } => { k: [], result: EncodeValidatedReference(reference) };

    #[k::requires(!string::eq(ReferenceError(reference), ""))]
    refuse_decoded_reference: {
        k: [Request::Encode(reference)], result: _,
    } => { k: [], result: Wire::Refused(ReferenceError(reference)) };
}

#[k::end(finished)]
pub fn decoded(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Wire::Decoded(_)), .. }: ReferenceCodec,
) {
}

#[k::end(finished)]
pub fn encoded(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Wire::Encoded(_, _)), .. }: ReferenceCodec,
) {
}

#[k::end(refused)]
pub fn refused(
    reason: k::Term<string::String>,
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Wire::Refused(reason)), .. }: ReferenceCodec,
) -> k::Term<string::String> {
    reason
}
