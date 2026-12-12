//! The Starstream ledger's read, client, and submission boundaries.

#[cfg(any(ledger_mode = "funding", ledger_mode = "publication"))]
pub mod account;
#[cfg(any(ledger_mode = "funding", ledger_mode = "publication", ledger_mode = "submit"))]
pub mod block;
#[cfg(ledger_mode = "funding")]
pub mod funding;
#[cfg(ledger_mode = "genesis")]
pub mod genesis;
#[cfg(ledger_mode = "client")]
pub mod client;
#[cfg(any(ledger_mode = "publication", ledger_mode = "read"))]
pub mod component;
#[cfg(any(ledger_mode = "read", ledger_mode = "submit"))]
pub mod live;
#[cfg(any(ledger_mode = "read", ledger_mode = "client"))]
mod lookup;
#[cfg(ledger_mode = "submit")]
mod nonce;
#[cfg(ledger_mode = "read")]
pub mod read;
#[cfg(ledger_mode = "publication")]
pub mod publication;
#[cfg(any(ledger_mode = "rpc_interface", ledger_mode = "publication", ledger_mode = "read"))]
pub mod rpc_interface;
#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "publication",
    ledger_mode = "funding",
    ledger_mode = "genesis",
    ledger_mode = "statement",
    ledger_mode = "submit",
    ledger_mode = "wire"
))]
mod reference;
#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "statement",
    ledger_mode = "genesis"
))]
pub mod snapshot;
#[cfg(ledger_mode = "statement")]
pub mod statement;
#[cfg(ledger_mode = "submit")]
pub mod submit;
#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "statement"
))]
pub mod transaction;
#[cfg(ledger_mode = "wire")]
pub mod wire;

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "statement",
    ledger_mode = "wire"
))]
use k::builtin::{Bytes, Int};
#[cfg(any(ledger_mode = "read", ledger_mode = "client"))]
use k::builtin::{List, string};
#[cfg(any(ledger_mode = "read", ledger_mode = "client"))]
use snapshot::OutputSnapshot;
#[cfg(any(ledger_mode = "read", ledger_mode = "client"))]
use transaction::PublishedTransaction;

#[cfg(any(ledger_mode = "client", ledger_mode = "statement", ledger_mode = "wire"))]
k::sorts! { OutputRef; }

// Reference-only fixtures use creation references as symbolic identities.
// Native identities are distinct from spendable output references.
#[cfg(any(ledger_mode = "read", ledger_mode = "submit"))]
k::sorts! {
    Coroutine;
    OutputRef: Coroutine;
    NativeId: Coroutine;
}

#[cfg(any(ledger_mode = "read", ledger_mode = "submit"))]
#[k::constructors(sort = NativeId, result = k::KResult)]
pub enum Identity {
    #[k::syntax("coroutineId({seed}, {index})")]
    Id { seed: Bytes, index: Int },
}

#[cfg(ledger_mode = "read")]
k::sorts! {
    ReadRequest: k::KItem;
}

#[cfg(any(ledger_mode = "read", ledger_mode = "client"))]
k::sorts! {
    ReadResult;
}

#[cfg(any(
    ledger_mode = "read",
    ledger_mode = "client",
    ledger_mode = "submit",
    ledger_mode = "statement",
    ledger_mode = "wire"
))]
#[k::constructors(sort = OutputRef, result = k::KResult)]
pub enum Reference {
    #[k::syntax("genesisOutput({index})")]
    Genesis { index: Int },
    #[k::syntax("transactionOutput({digest}, {index})")]
    Transaction { digest: Bytes, index: Int },
}

#[cfg(ledger_mode = "read")]
#[k::constructors(sort = ReadRequest, result = k::KResult)]
pub enum Read {
    #[k::syntax("getGenesis")]
    GetGenesis(),
    #[k::syntax("getInputUtxo({reference})")]
    GetInput { reference: OutputRef },
    #[k::syntax("getTransaction({digest})")]
    GetTransaction { digest: Bytes },
    #[k::syntax("getContract({digest})")]
    GetContract { digest: Bytes },
}

#[cfg(any(ledger_mode = "read", ledger_mode = "client"))]
#[k::constructors(sort = ReadResult, result = k::KResult, internal)]
pub enum Result {
    #[k::syntax("#ledgerReadPending")]
    Pending(),
    #[k::syntax("#resolvedGenesis({outputs})")]
    GenesisOutputs { outputs: List<OutputSnapshot> },
    #[k::syntax("#resolvedOutput({output})")]
    Output { output: OutputSnapshot },
    #[k::syntax("#resolvedTransaction({transaction})")]
    Published { transaction: PublishedTransaction },
    #[k::syntax("#resolvedComponent({component})")]
    Component { component: Bytes },
    #[k::syntax("#ledgerReadRejected({reason})")]
    Rejected { reason: string::String },
}
