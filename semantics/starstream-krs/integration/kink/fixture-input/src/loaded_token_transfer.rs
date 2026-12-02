//! Source inputs and callbacks for a restored token's transfer.

use crate::Request;
use k::builtin::{Bytes, Int, KSequence, List, bytes};

k::sorts! { TransferCallback; }

#[k::constructors(sort = TransferCallback, result = k::KResult, internal)]
pub enum Callback {
    #[k::syntax("#transferDetach({token}, {holder}, {count})")]
    Detach { token: Int, holder: Int, count: Int },
    #[k::syntax("#transferAttach({token}, {holder}, {count})")]
    Attach { token: Int, holder: Int, count: Int },
}

#[k::configuration]
pub struct LoadedTokenTransfer {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell(name = "paymentSource")]
    pub payment_source: Bytes,
    #[k::cell(name = "tokenSource")]
    pub token_source: Bytes,
    #[k::cell]
    pub prepare: Bytes,
    #[k::cell]
    pub transfer: Bytes,
    #[k::cell(name = "tokenInitial")]
    pub token_initial: Int,
    #[k::cell(name = "tokenFinal")]
    pub token_final: Int,
    #[k::cell(name = "initialOwner")]
    pub initial_owner: Int,
    #[k::cell(name = "finalOwner")]
    pub final_owner: Int,
    #[k::cell]
    pub callbacks: List<TransferCallback>,
}

impl LoadedTokenTransfer {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "PAYMENT_SOURCE", default = bytes::empty())] payment_source: Bytes,
        #[k::config_var(name = "TOKEN_SOURCE", default = bytes::empty())] token_source: Bytes,
        #[k::config_var(name = "PREPARE", default = bytes::empty())] prepare: Bytes,
        #[k::config_var(name = "TRANSFER", default = bytes::empty())] transfer: Bytes,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            payment_source,
            token_source,
            prepare,
            transfer,
            token_initial: 0,
            token_final: 0,
            initial_owner: 0,
            final_owner: 0,
            callbacks: [],
        }
    }
}
