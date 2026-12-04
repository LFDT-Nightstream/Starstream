//! Width constraints for the decoded Starstream ledger interface.

use crate::snapshot::{Origin, Output, OutputSnapshot, OutputToken, PreviousInput, Token, TokenSource};
use crate::{OutputRef, Reference};
use k::builtin::{Bool, Bytes, Int, List, bytes, string};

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
    #[k::requires(ValidDigest(contract) && ValidOrigin(input) && ValidTokens(tokens))]
    valid_snapshot: (Output::Snapshot(contract, _, _, _, _, input, tokens)) => "";
    #[k::requires(!ValidDigest(contract))]
    invalid_contract: (Output::Snapshot(contract, _, _, _, _, _, _)) => "invalid-contract-digest";
    #[k::requires(ValidDigest(contract) && !ValidOrigin(input))]
    invalid_lineage: (Output::Snapshot(contract, _, _, _, _, input, _)) => "invalid-previous-input-index";
    #[k::requires(ValidDigest(contract) && ValidOrigin(input) && !ValidTokens(tokens))]
    invalid_token: (Output::Snapshot(contract, _, _, _, _, input, tokens)) => "invalid-token";
}

#[k::function(total)]
fn ValidTokens(tokens: k::Term<List<OutputToken>>) -> k::Term<Bool>;

k::equations! {
    for ValidTokens;
    all_tokens_valid: ([]) => true;
    minted_token: ([Token::Attached(contract, _, _, TokenSource::Minted(index)), rest @ ..]) =>
        ValidDigest(contract) && ValidIndex(index) && ValidTokens(rest);
    carried_token: ([Token::Attached(contract, _, _, TokenSource::Carried(transaction, index)), rest @ ..]) =>
        ValidDigest(contract) && ValidDigest(transaction) && ValidIndex(index) && ValidTokens(rest);
}

k::equations! {
    for ValidOrigin;
    new_output: (Origin::New()) => true;
    continued_output: (Origin::Continued(index)) => ValidIndex(index);
}
