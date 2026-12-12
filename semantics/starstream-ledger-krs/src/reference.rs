//! Width constraints for the decoded Starstream ledger interface.

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit"
))]
use crate::snapshot::{Origin, Output, OutputSnapshot, PreviousInput};
#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "wire"
))]
use crate::{OutputRef, Reference};
use k::builtin::{Bool, Bytes, bytes};
#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "statement",
    ledger_mode = "wire"
))]
use k::builtin::Int;
#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "wire"
))]
use k::builtin::string;

#[k::function(total, internal)]
pub fn ValidDigest(digest: k::Term<Bytes>) -> k::Term<Bool> {
    bytes::length(digest) == 32
}

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "statement",
    ledger_mode = "wire"
))]
#[k::function(total, internal)]
pub fn ValidIndex(index: k::Term<Int>) -> k::Term<Bool> {
    index >= 0 && index <= 4_294_967_295
}

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "wire"
))]
#[k::function(total, internal)]
pub fn ReferenceError(reference: k::Term<OutputRef>) -> k::Term<string::String>;

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "wire"
))]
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

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit"
))]
#[k::function(total, internal)]
pub fn SnapshotError(snapshot: k::Term<OutputSnapshot>) -> k::Term<string::String>;

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit"
))]
#[k::function(total)]
fn ValidOrigin(origin: k::Term<PreviousInput>) -> k::Term<Bool>;

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit"
))]
k::equations! {
    for SnapshotError;
    #[k::requires(ValidDigest(contract) && ValidOrigin(input))]
    valid_snapshot: (Output::Snapshot(contract, _, _, _, _, input)) => "";
    #[k::requires(!ValidDigest(contract))]
    invalid_contract: (Output::Snapshot(contract, _, _, _, _, _)) => "invalid-contract-digest";
    #[k::requires(ValidDigest(contract) && !ValidOrigin(input))]
    invalid_lineage: (Output::Snapshot(contract, _, _, _, _, input)) => "invalid-previous-input-index";
}

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit"
))]
k::equations! {
    for ValidOrigin;
    new_output: (Origin::New()) => true;
    continued_output: (Origin::Continued(index)) => ValidIndex(index);
}
