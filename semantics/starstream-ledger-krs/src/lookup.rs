//! Shared lookup in the ledger's published view.

use crate::reference::{ReferenceError, SnapshotError};
use crate::snapshot::OutputSnapshot;
use crate::transaction::{Published, PublishedTransaction};
use crate::{OutputRef, ReadResult, Reference, Result};
use k::builtin::{Bytes, Int, List, Map, list, map, string};

k::sorts! { OutputSource; }

#[k::constructors(sort = OutputSource, result = k::KResult, internal)]
pub enum OutputView {
    #[k::syntax("#outputsByTransaction({transactions})")]
    Snapshots { transactions: Map<Bytes, List<OutputSnapshot>> },
    #[k::syntax("#publishedTransactions({transactions})")]
    Transactions { transactions: Map<Bytes, PublishedTransaction> },
}

#[k::function(partial, internal)]
pub fn ResolveOutput(
    reference: k::Term<OutputRef>,
    genesis: k::Term<List<OutputSnapshot>>,
    source: k::Term<OutputSource>,
) -> k::Term<ReadResult> {
    if string::eq(ReferenceError(reference), "") {
        FindOutput(reference, genesis, source)
    } else {
        Result::Rejected(ReferenceError(reference))
    }
}

#[k::function(partial)]
fn FindOutput(
    reference: k::Term<OutputRef>,
    genesis: k::Term<List<OutputSnapshot>>,
    source: k::Term<OutputSource>,
) -> k::Term<ReadResult>;

#[k::function(total)]
fn TransactionOutputs(transaction: k::Term<PublishedTransaction>) -> k::Term<List<OutputSnapshot>>;

k::equations! {
    for TransactionOutputs;
    transaction_outputs: (Published::Contents(_, outputs, _, _, _)) => outputs;
}

#[k::function(partial)]
fn OutputAt(outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>) -> k::Term<ReadResult>;

k::equations! {
    for FindOutput;
    genesis_output: (Reference::Genesis(index), genesis, _) => OutputAt(genesis, index);
    #[k::requires(map::in_keys(digest, transactions))]
    projected_output: (Reference::Transaction(digest, index), _, OutputView::Snapshots(transactions)) =>
        OutputAt(map::get(transactions, digest), index);
    #[k::requires(!map::in_keys(digest, transactions))]
    missing_projection: (Reference::Transaction(digest, _), _, OutputView::Snapshots(transactions)) =>
        Result::Rejected("transaction-not-found");
    #[k::requires(map::in_keys(digest, transactions))]
    published_output: (Reference::Transaction(digest, index), _, OutputView::Transactions(transactions)) =>
        OutputAt(TransactionOutputs(map::get(transactions, digest)), index);
    #[k::requires(!map::in_keys(digest, transactions))]
    missing_transaction: (Reference::Transaction(digest, _), _, OutputView::Transactions(transactions)) =>
        Result::Rejected("transaction-not-found");
}

k::equations! {
    for OutputAt;
    #[k::requires(index >= 0 && index < list::size(outputs))]
    output_found: (outputs, index) => CheckedOutput(list::get(outputs, index));
    #[k::requires(index < 0 || index >= list::size(outputs))]
    output_not_found: (outputs, index) => Result::Rejected("output-not-found");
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
