//! Paired source inputs and the observation of a loaded token callback.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, bytes};

k::sorts! { LoadedTokenAttachment; }

#[k::constructors(sort = LoadedTokenAttachment, result = k::KResult, internal)]
pub enum Attachment {
    #[k::syntax("#loadedAttachmentPending")]
    Pending(),
    #[k::syntax("#loadedTokenAttached({token}, {token_process}, {utxo}, {utxo_process})")]
    Attached {
        token: Int,
        token_process: Int,
        utxo: Int,
        utxo_process: Int,
    },
}

#[k::configuration]
pub struct LoadedTokenReplay {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell(name = "paymentSource")]
    pub payment_source: Bytes,
    #[k::cell(name = "tokenSource")]
    pub token_source: Bytes,
    #[k::cell(name = "initialCount")]
    pub initial_count: Int,
    #[k::cell]
    pub recipient: Int,
    #[k::cell(name = "tokenInitial")]
    pub token_initial: Int,
    #[k::cell(name = "tokenFinal")]
    pub token_final: Int,
    #[k::cell(name = "outputRecipient")]
    pub output_recipient: Int,
    #[k::cell]
    pub attachment: LoadedTokenAttachment,
    #[k::cell(name = "executionReplayed")]
    pub execution_replayed: Bool,
}

impl LoadedTokenReplay {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "PAYMENT_SOURCE", default = bytes::empty())] payment_source: Bytes,
        #[k::config_var(name = "TOKEN_SOURCE", default = bytes::empty())] token_source: Bytes,
        #[k::config_var(name = "INITIAL_COUNT", default = 0)] initial_count: Int,
        #[k::config_var(name = "RECIPIENT", default = 0)] recipient: Int,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            payment_source,
            token_source,
            initial_count,
            recipient,
            token_initial: 0,
            token_final: 0,
            output_recipient: 0,
            attachment: Attachment::Pending(),
            execution_replayed: false,
        }
    }
}
