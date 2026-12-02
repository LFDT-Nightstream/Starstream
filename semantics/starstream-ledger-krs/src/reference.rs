//! Width constraints for the decoded Starstream ledger interface.

use crate::snapshot::{Origin, Output, OutputSnapshot, PreviousInput};
use crate::{OutputRef, Reference};
use k::builtin::{Bool, Bytes, Int, bytes, string};

#[k::function(total, internal)]
pub fn ValidDigest(digest: k::Term<Bytes>) -> k::Term<Bool> {
    bytes::length(digest) == 32
}

#[k::function(total, internal)]
pub fn ValidIndex(index: k::Term<Int>) -> k::Term<Bool> {
    index >= 0 && index <= 4_294_967_295
}

#[k::function(total, internal)]
pub fn ReferenceError(reference: k::Term<OutputRef>) -> k::Term<string::String>;

k::equations! {
    for ReferenceError;
    #[k::requires(ValidIndex(index))]
    valid_genesis: (Reference::Genesis(index)) => "";
    #[k::requires(!ValidIndex(index))]
    invalid_genesis_index: (Reference::Genesis(index)) => "invalid-output-index";
    #[k::requires(ValidDigest(digest) && ValidIndex(index))]
    valid_transaction: (Reference::Transaction(digest, index)) => "";
    #[k::requires(ValidDigest(digest) && !ValidIndex(index))]
    invalid_transaction_index: (Reference::Transaction(digest, index)) => "invalid-output-index";
    #[k::requires(!ValidDigest(digest))]
    invalid_transaction_digest: (Reference::Transaction(digest, _)) => "invalid-transaction-digest";
}

#[k::function(total, internal)]
pub fn SnapshotError(snapshot: k::Term<OutputSnapshot>) -> k::Term<string::String>;

#[k::function(total)]
fn ValidOrigin(origin: k::Term<PreviousInput>) -> k::Term<Bool>;

k::equations! {
    for SnapshotError;
    #[k::requires(ValidDigest(contract) && ValidOrigin(input))]
    valid_snapshot: (Output::Snapshot(contract, _, _, _, _, input)) => "";
    #[k::requires(!ValidDigest(contract))]
    invalid_contract: (Output::Snapshot(contract, _, _, _, _, _)) => "invalid-contract-digest";
    #[k::requires(ValidDigest(contract) && !ValidOrigin(input))]
    invalid_lineage: (Output::Snapshot(contract, _, _, _, _, input)) => "invalid-previous-input-index";
}

k::equations! {
    for ValidOrigin;
    new_output: (Origin::New()) => true;
    continued_output: (Origin::Continued(index)) => ValidIndex(index);
}
