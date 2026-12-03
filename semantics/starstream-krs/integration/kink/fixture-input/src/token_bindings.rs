//! Source fixtures and projected Quint resource bindings.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes};

k::sorts! { TokenBindingObservation; }

#[k::constructors(sort = TokenBindingObservation, result = k::KResult, internal)]
pub enum Bindings {
    #[k::syntax("#tokenBindingsPending")]
    Pending(),
    #[k::syntax("#inputTokenBindings({utxo}, {token}, {owner}, {owned_attach_rejected})")]
    Input {
        utxo: Int,
        token: Int,
        owner: Int,
        owned_attach_rejected: Bool,
    },
    #[k::syntax(
        "#attachmentBindings({token}, {owner}, {callback_destination}, {wrong_interface_rejected}, {repeat_attach_rejected})"
    )]
    Attachment {
        token: Int,
        owner: Int,
        callback_destination: Int,
        wrong_interface_rejected: Bool,
        repeat_attach_rejected: Bool,
    },
}

#[k::configuration]
pub struct TokenBindings {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell(name = "paymentSource")]
    pub payment_source: Bytes,
    #[k::cell(name = "tokenSource")]
    pub token_source: Bytes,
    #[k::cell]
    pub extension: Bytes,
    #[k::cell(name = "initialCount")]
    pub initial_count: Int,
    #[k::cell]
    pub recipient: Int,
    #[k::cell]
    pub bindings: TokenBindingObservation,
    #[k::cell]
    pub aliases: List<Int>,
}

impl TokenBindings {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "PAYMENT_SOURCE", default = bytes::empty())] payment_source: Bytes,
        #[k::config_var(name = "TOKEN_SOURCE", default = bytes::empty())] token_source: Bytes,
        #[k::config_var(name = "EXTENSION", default = bytes::empty())] extension: Bytes,
        #[k::config_var(name = "INITIAL_COUNT", default = 0)] initial_count: Int,
        #[k::config_var(name = "RECIPIENT", default = 17)] recipient: Int,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            payment_source,
            token_source,
            extension,
            initial_count,
            recipient,
            bindings: Bindings::Pending(),
            aliases: [],
        }
    }
}
