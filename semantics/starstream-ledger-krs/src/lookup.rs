//! Shared lookup in the ledger's published view.

use crate::reference::{ReferenceError, SnapshotError};
use crate::snapshot::OutputSnapshot;
#[cfg(ledger_mode = "read")]
use crate::transaction::{Published, PublishedTransaction};
use crate::{OutputRef, ReadResult, Reference, Result};
use k::builtin::{Bytes, Int, List, Map, list, map, string};

#[cfg(ledger_mode = "client")]
#[k::function(partial, internal)]
pub fn ResolveSnapshotOutput(
    reference: k::Term<OutputRef>,
    genesis: k::Term<List<OutputSnapshot>>,
    transactions: k::Term<Map<Bytes, List<OutputSnapshot>>>,
) -> k::Term<ReadResult> {
    if string::eq(ReferenceError(reference), "") {
        FindSnapshotOutput(reference, genesis, transactions)
    } else {
        Result::Rejected(ReferenceError(reference))
    }
}

#[cfg(ledger_mode = "read")]
#[k::function(partial, internal)]
pub fn ResolvePublishedOutput(
    reference: k::Term<OutputRef>,
    genesis: k::Term<List<OutputSnapshot>>,
    transactions: k::Term<Map<Bytes, PublishedTransaction>>,
) -> k::Term<ReadResult> {
    if string::eq(ReferenceError(reference), "") {
        FindPublishedOutput(reference, genesis, transactions)
    } else {
        Result::Rejected(ReferenceError(reference))
    }
}

#[cfg(ledger_mode = "client")]
#[k::function(partial)]
fn FindSnapshotOutput(
    reference: k::Term<OutputRef>,
    genesis: k::Term<List<OutputSnapshot>>,
    transactions: k::Term<Map<Bytes, List<OutputSnapshot>>>,
) -> k::Term<ReadResult>;

#[cfg(ledger_mode = "read")]
#[k::function(partial)]
fn FindPublishedOutput(
    reference: k::Term<OutputRef>,
    genesis: k::Term<List<OutputSnapshot>>,
    transactions: k::Term<Map<Bytes, PublishedTransaction>>,
) -> k::Term<ReadResult>;

#[cfg(ledger_mode = "read")]
#[k::function(total)]
fn TransactionOutputs(transaction: k::Term<PublishedTransaction>) -> k::Term<List<OutputSnapshot>>;

#[cfg(ledger_mode = "read")]
k::equations! {
    for TransactionOutputs;
    transaction_outputs: (Published::Contents(_, outputs, _, _, _)) => outputs;
}

#[k::function(partial)]
fn OutputAt(outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>) -> k::Term<ReadResult>;

#[cfg(ledger_mode = "client")]
k::equations! {
    for FindSnapshotOutput;
    genesis_snapshot_output: (Reference::Genesis(index), genesis, _) => OutputAt(genesis, index);
    #[k::requires(map::in_keys(digest, transactions))]
    projected_output: (Reference::Transaction(digest, index), _, transactions) =>
        OutputAt(map::get(transactions, digest), index);
    #[k::requires(!map::in_keys(digest, transactions))]
    missing_projection: (Reference::Transaction(digest, _), _, transactions) =>
        Result::Rejected("transaction-not-found");
}

#[cfg(ledger_mode = "read")]
k::equations! {
    for FindPublishedOutput;
    genesis_published_output: (Reference::Genesis(index), genesis, _) => OutputAt(genesis, index);
    #[k::requires(map::in_keys(digest, transactions))]
    published_output: (Reference::Transaction(digest, index), _, transactions) =>
        OutputAt(TransactionOutputs(map::get(transactions, digest)), index);
    #[k::requires(!map::in_keys(digest, transactions))]
    missing_transaction: (Reference::Transaction(digest, _), _, transactions) =>
        Result::Rejected("transaction-not-found");
}

k::equations! {
    for OutputAt;
    #[k::requires(index < list::size(outputs))]
    output_found: (outputs, index) => CheckedOutput(list::get(outputs, index));
    #[k::equation(owise)]
    output_not_found: (_, _) => Result::Rejected("output-not-found");
}

#[k::function(total)]
fn CheckedOutput(snapshot: k::Term<OutputSnapshot>) -> k::Term<ReadResult> {
    if string::eq(SnapshotError(snapshot), "") { Result::Output(snapshot) }
    else { Result::Rejected(SnapshotError(snapshot)) }
}

#[cfg(ledger_mode = "read")]
#[k::function(partial, internal)]
pub fn ResolveLiveOutput(
    reference: k::Term<OutputRef>,
    live: k::Term<Map<OutputRef, crate::live::LiveOutput>>,
) -> k::Term<ReadResult> {
    if !string::eq(ReferenceError(reference), "") {
        Result::Rejected(ReferenceError(reference))
    } else if map::in_keys(reference, live) {
        LiveSnapshot(map::get(live, reference))
    } else {
        Result::Rejected("utxo-not-found")
    }
}

#[cfg(ledger_mode = "read")]
#[k::function(total)]
fn LiveSnapshot(output: k::Term<crate::live::LiveOutput>) -> k::Term<ReadResult>;

#[cfg(ledger_mode = "read")]
k::equations! {
    for LiveSnapshot;
    live_snapshot: (crate::live::Live::Unspent(_, output)) => CheckedOutput(output);
}
