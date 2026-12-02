//! Source inputs and projected observations of signed token statement replay.

use crate::Request;
use crate::token_replay::{ReplayInputToken, ReplayOutputToken};
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes};

#[k::configuration]
pub struct SignerTokenStatement {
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
    #[k::cell(name = "inputTokens")]
    pub input_tokens: List<ReplayInputToken>,
    #[k::cell(name = "outputTokens")]
    pub output_tokens: List<ReplayOutputToken>,
    #[k::cell(name = "assertedSigners")]
    pub asserted_signers: List<Int>,
    #[k::cell(name = "statementSigners")]
    pub statement_signers: List<Int>,
    #[k::cell]
    pub replayed: Bool,
    #[k::cell(name = "missingTokenInputRejected")]
    pub missing_token_input_rejected: Bool,
    #[k::cell(name = "missingSignerRejected")]
    pub missing_signer_rejected: Bool,
    #[k::cell(name = "wrongTokenIdRejected")]
    pub wrong_token_id_rejected: Bool,
}

impl SignerTokenStatement {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "PAYMENT_SOURCE", default = bytes::empty())] payment_source: Bytes,
        #[k::config_var(name = "TOKEN_SOURCE", default = bytes::empty())] token_source: Bytes,
        #[k::config_var(name = "EXTENSION", default = bytes::empty())] extension: Bytes,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            payment_source,
            token_source,
            extension,
            input_tokens: [],
            output_tokens: [],
            asserted_signers: [],
            statement_signers: [],
            replayed: false,
            missing_token_input_rejected: false,
            missing_signer_rejected: false,
            wrong_token_id_rejected: false,
        }
    }
}
