//! Resolve inputs from the ledger client's published transaction view.

use crate::snapshot::OutputSnapshot;
use crate::{Read, ReadRequest, ReadResult, Reference, Result};
use k::builtin::{Bytes, Int, KSequence, List, Map, list, map, string};

#[k::configuration]
pub struct LedgerRead {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub genesis: List<OutputSnapshot>,
    #[k::cell]
    pub transactions: Map<Bytes, List<OutputSnapshot>>,
    #[k::cell]
    pub contracts: Map<Bytes, Bytes>,
    #[k::cell]
    pub result: ReadResult,
}

impl LedgerRead {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: ReadRequest,
        #[k::config_var(name = "GENESIS", default = [])] genesis: List<OutputSnapshot>,
        #[k::config_var(name = "TRANSACTIONS", default = map::empty())] transactions: Map<Bytes, List<OutputSnapshot>>,
        #[k::config_var(name = "CONTRACTS", default = map::empty())] contracts: Map<Bytes, Bytes>,
    ) -> Self {
        Self { k: k::k![request], genesis, transactions, contracts, result: Result::Pending() }
    }
}

k::rules! {
    for LedgerRead;

    lookup_genesis: {
        k: [Read::GetInput(Reference::Genesis(index))], genesis, result: _,
    } => { k: [], result: OutputAt(genesis, index) };

    #[k::requires(map::in_keys(digest, transactions))]
    lookup_transaction: {
        k: [Read::GetInput(Reference::Transaction(digest, index))], transactions, result: _,
    } => { k: [], result: OutputAt(map::get(transactions, digest), index) };

    #[k::requires(!map::in_keys(digest, transactions))]
    absent_transaction: {
        k: [Read::GetInput(Reference::Transaction(digest, _))], transactions, result: _,
    } => { k: [], result: Result::Rejected("transaction-not-found") };

    #[k::requires(map::in_keys(digest, contracts))]
    lookup_contract: {
        k: [Read::GetContract(digest)], contracts, result: _,
    } => { k: [], result: Result::Component(map::get(contracts, digest)) };

    #[k::requires(!map::in_keys(digest, contracts))]
    absent_contract: {
        k: [Read::GetContract(digest)], contracts, result: _,
    } => { k: [], result: Result::Rejected("contract-not-found") };
}

#[k::function(total, internal)]
pub fn OutputAt(outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>) -> k::Term<ReadResult>;

k::equations! {
    for OutputAt;
    #[k::requires(index >= 0 && index < list::size(outputs))]
    output_found: (outputs, index) => Result::Output(list::get(outputs, index));
    #[k::requires(index < 0 || index >= list::size(outputs))]
    output_not_found: (outputs, index) => Result::Rejected("output-not-found");
}

#[k::end(finished)]
pub fn found_output(
    k::cells! { result: k::configuration::Cell(Result::Output(_)), .. }: LedgerRead,
) {}

#[k::end(finished)]
pub fn found_contract(
    k::cells! { result: k::configuration::Cell(Result::Component(_)), .. }: LedgerRead,
) {}

#[k::end(refused)]
pub fn read_rejected(
    reason: k::Term<string::String>,
    k::cells! { result: k::configuration::Cell(Result::Rejected(reason)), .. }: LedgerRead,
) -> k::Term<string::String> {
    reason
}
