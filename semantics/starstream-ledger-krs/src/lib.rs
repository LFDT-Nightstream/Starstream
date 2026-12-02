//! The Starstream ledger's input-resolution protocol.

#[cfg(ledger_mode = "read")]
pub mod read;
pub mod snapshot;
#[cfg(ledger_mode = "submit")]
pub mod submit;

use k::builtin::{Bytes, Int, string};
use snapshot::OutputSnapshot;

k::sorts! {
    OutputRef;
    ReadRequest: k::KItem;
    ReadResult;
}

#[k::constructors(sort = OutputRef, result = k::KResult)]
pub enum Reference {
    #[k::syntax("genesisOutput({index})")]
    Genesis { index: Int },
    #[k::syntax("transactionOutput({digest}, {index})")]
    Transaction { digest: Bytes, index: Int },
}

#[k::constructors(sort = ReadRequest, result = k::KResult)]
pub enum Read {
    #[k::syntax("getInputUtxo({reference})")]
    GetInput { reference: OutputRef },
    #[k::syntax("getContract({digest})")]
    GetContract { digest: Bytes },
}

#[k::constructors(sort = ReadResult, result = k::KResult, internal)]
pub enum Result {
    #[k::syntax("#ledgerReadPending")]
    Pending(),
    #[k::syntax("#resolvedOutput({output})")]
    Output { output: OutputSnapshot },
    #[k::syntax("#resolvedComponent({component})")]
    Component { component: Bytes },
    #[k::syntax("#ledgerReadRejected({reason})")]
    Rejected { reason: string::String },
}
