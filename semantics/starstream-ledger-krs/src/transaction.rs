//! Decoded transaction contents visible to ledger readers.

use crate::OutputRef;
use crate::snapshot::OutputSnapshot;
use k::builtin::{Bytes, Int, List, Map, Set, string};

k::sorts! {
    TransactionEvent;
    PublishedTransaction;
}

#[k::constructors(sort = TransactionEvent, result = k::KResult)]
pub enum Event {
    #[k::syntax("transactionEvent({abi}, {name}, {payload})")]
    Event {
        abi: string::String,
        name: string::String,
        payload: Bytes,
    },
}

#[k::constructors(sort = PublishedTransaction, result = k::KResult)]
pub enum Published {
    #[k::syntax("transactionContents({inputs}, {outputs}, {events}, {nonces}, {required_signers})")]
    Contents {
        inputs: List<OutputRef>,
        outputs: List<OutputSnapshot>,
        events: List<TransactionEvent>,
        nonces: Map<Bytes, Int>,
        required_signers: Set<Int>,
    },
}
