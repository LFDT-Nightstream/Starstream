//! Source inputs and the mixed-token statement projected from the interleaver.

use crate::Request;
use crate::token_replay::{ReplayInputToken, ReplayOutputToken};
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes};

#[k::configuration]
pub struct MixedTokenReplay {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell(name = "paymentSource")]
    pub payment_source: Bytes,
    #[k::cell(name = "tokenSource")]
    pub token_source: Bytes,
    #[k::cell(name = "mintSource")]
    pub mint_source: Bytes,
    #[k::cell]
    pub extension: Bytes,
    #[k::cell(name = "inputTokens")]
    pub input_tokens: List<ReplayInputToken>,
    #[k::cell(name = "outputTokens")]
    pub output_tokens: List<ReplayOutputToken>,
    #[k::cell(name = "tokenProcesses")]
    pub token_processes: List<Int>,
    #[k::cell]
    pub replayed: Bool,
}

impl MixedTokenReplay {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "PAYMENT_SOURCE", default = bytes::empty())] payment_source: Bytes,
        #[k::config_var(name = "TOKEN_SOURCE", default = bytes::empty())] token_source: Bytes,
        #[k::config_var(name = "MINT_SOURCE", default = bytes::empty())] mint_source: Bytes,
        #[k::config_var(name = "EXTENSION", default = bytes::empty())] extension: Bytes,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            payment_source,
            token_source,
            mint_source,
            extension,
            input_tokens: [],
            output_tokens: [],
            token_processes: [],
            replayed: false,
        }
    }
}
