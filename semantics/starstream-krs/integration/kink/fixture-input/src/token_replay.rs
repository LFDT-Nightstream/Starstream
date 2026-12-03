//! Paired source inputs and typed token observations at the replay boundary.

use k::builtin::{Int, List};
#[cfg(fixture_mode = "token_replay")]
use k::builtin::{Bool, Bytes, KSequence, bytes, string};

k::sorts! { ReplayInputToken; ReplayOutputToken; }
#[cfg(fixture_mode = "token_replay")]
k::sorts! { TokenReplayRequest; TokenReplayChecks; }

#[cfg(fixture_mode = "token_replay")]
#[k::constructors(sort = TokenReplayRequest, result = k::KResult)]
pub enum Operation {
    #[k::syntax("observe-token-replay")]
    Observe(),
}

#[k::constructors(sort = ReplayInputToken, result = k::KResult, internal)]
pub enum Input {
    #[k::syntax("#inputToken({owner}, {storage})")]
    Input { owner: Int, storage: List<Int> },
}

#[k::constructors(sort = ReplayOutputToken, result = k::KResult, internal)]
pub enum Output {
    #[k::syntax("#outputToken({id}, {owner}, {storage})")]
    Output { id: Int, owner: Int, storage: List<Int> },
}

#[cfg(fixture_mode = "token_replay")]
#[k::constructors(sort = TokenReplayChecks, result = k::KResult, internal)]
pub enum Replay {
    #[k::syntax("#tokenReplayPending")]
    Pending(),
    #[k::syntax("#tokenReplayVerified({missing}, {id}, {owner}, {interface}, {storage}, {extra_input_owner})")]
    Verified { missing: Bool, id: Bool, owner: Bool, interface: Bool, storage: Bool, extra_input_owner: Bool },
    #[k::syntax("#mintedPaymentRecipient({recipient})")]
    PaymentRecipient { recipient: Int },
    #[k::syntax("#mintedPaymentSatisfiability({missing_token_output}, {changed_mint_selector})")]
    Satisfiability { missing_token_output: Bool, changed_mint_selector: Bool },
}

#[cfg(fixture_mode = "token_replay")]
#[k::configuration]
pub struct TokenReplay {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: TokenReplayRequest,
    #[k::cell]
    pub source: Bytes,
    #[k::cell]
    pub extension: Bytes,
    #[k::cell]
    pub script: string::String,
    #[k::cell(name = "inputTokens")]
    pub input_tokens: List<ReplayInputToken>,
    #[k::cell(name = "outputTokens")]
    pub output_tokens: List<ReplayOutputToken>,
    #[k::cell(name = "tokenProcesses")]
    pub token_processes: List<Int>,
    #[k::cell]
    pub replay: TokenReplayChecks,
}

#[cfg(fixture_mode = "token_replay")]
impl TokenReplay {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: TokenReplayRequest,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "EXTENSION", default = bytes::empty())] extension: Bytes,
        #[k::config_var(name = "SCRIPT", default = "main")] script: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            extension,
            script,
            input_tokens: [],
            output_tokens: [],
            token_processes: [],
            replay: Replay::Pending(),
        }
    }
}
