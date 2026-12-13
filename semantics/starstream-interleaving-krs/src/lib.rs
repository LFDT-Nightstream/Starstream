//! Transaction interleaving checkpoints for process replay.

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
use k::builtin::{KSequence, Map, kequal, list, map};

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "coordinator-scheduler"
)))]
use k::builtin::{Bool, Int, List};

#[cfg(interleaving_mode = "utxo-scan")]
mod utxo_scan;

#[cfg(any(
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-execution"
))]
mod token_attach;

#[cfg(interleaving_mode = "transaction-commitment")]
pub mod transaction_commitment;

#[cfg(interleaving_mode = "token-output-tail")]
mod token_output_tail;

#[cfg(interleaving_mode = "transaction-finalization")]
mod transaction_finalization;

#[cfg(interleaving_mode = "transaction-loading")]
mod transaction_loading;

#[cfg(interleaving_mode = "effect-trace")]
mod effect_trace;

#[cfg(interleaving_mode = "utxo-output-action")]
mod utxo_output_action;

#[cfg(interleaving_mode = "transaction-execution")]
mod transaction_execution;

#[cfg(interleaving_mode = "coordinator-scheduler")]
mod coordinator_scheduler;

#[cfg(interleaving_mode = "token-loading")]
mod token_loading;

#[cfg(not(any(
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "coordinator-scheduler"
)))]
k::sorts! {
    TransactionPhase;
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
k::sorts! {
    DeclaredTokenOutput;
    TokenGetterCheckpoint;
    TokenGetterStep: k::KItem;
    TokenGetterResult;
}

#[cfg(not(any(
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::constructors(sort = TransactionPhase, result = k::KResult, internal)]
pub enum Phase {
    #[k::syntax("#loading")]
    Loading(),
    #[k::syntax("#running")]
    Running(),
    #[k::syntax("#finished")]
    Finished(),
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::constructors(sort = DeclaredTokenOutput, result = k::KResult, internal)]
pub enum Output {
    #[k::syntax("#declaredTokenOutput({token}, {owner}, {storage})")]
    Token {
        token: Int,
        owner: Int,
        storage: List<Int>,
    },
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::constructors(sort = TokenGetterCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax(
        "#tokenGetterCheckpoint({phase}, {call_stack_empty}, {abi_read_remaining}, {output_cursor}, {next_utxo_id}, {next_token_id}, {interfaces}, {owners}, {outputs})"
    )]
    Before {
        phase: TransactionPhase,
        call_stack_empty: Bool,
        abi_read_remaining: Int,
        output_cursor: Int,
        next_utxo_id: Int,
        next_token_id: Int,
        interfaces: Map<Int, Int>,
        owners: Map<Int, Int>,
        outputs: List<DeclaredTokenOutput>,
    },
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::constructors(sort = TokenGetterStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#getTokenStorage({checkpoint}, {interface}, {storage})")]
    GetTokenStorage {
        checkpoint: TokenGetterCheckpoint,
        interface: Int,
        storage: List<Int>,
    },
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::constructors(sort = TokenGetterResult, result = k::KResult, internal)]
pub enum Result {
    #[k::syntax("#tokenGetterPending")]
    Pending(),
    #[k::syntax("#tokenGetterAdvanced({output_cursor})")]
    Advanced { output_cursor: Int },
    #[k::syntax("#tokenGetterDisabled")]
    Disabled(),
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::configuration]
pub struct TokenGetter {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: TokenGetterResult,
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
impl TokenGetter {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: TokenGetterStep) -> Self {
        Self {
            k: k::k![step],
            result: Result::Pending(),
        }
    }
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
k::rules! {
    for TokenGetter;

    read_token_output: { k: [Step::GetTokenStorage(checkpoint, interface, storage)], result: Result::Pending() }
        => { k: [], result: ReadToken(checkpoint, interface, storage) };
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::end(finished)]
pub fn getter_advanced(
    k::cells! { result: k::configuration::Cell(Result::Advanced(_)), .. }: TokenGetter,
) {
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::end(finished)]
pub fn getter_disabled(
    k::cells! { result: k::configuration::Cell(Result::Disabled()), .. }: TokenGetter,
) {
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::function(total)]
fn ReadToken(
    checkpoint: k::Term<TokenGetterCheckpoint>,
    interface: k::Term<Int>,
    storage: k::Term<List<Int>>,
) -> k::Term<TokenGetterResult>;

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
k::equations! {
    for ReadToken;
    ready: (Checkpoint::Before(Phase::Running(), true, 0, cursor, next_utxo, next_token, interfaces, owners, outputs), interface, storage) =>
        ReadAt(outputs, cursor, cursor - next_utxo, next_token, interfaces, owners, interface, storage);
    #[k::equation(owise)]
    not_ready: (_, _, _) => Result::Disabled();
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::function(total)]
fn ReadAt(
    outputs: k::Term<List<DeclaredTokenOutput>>,
    cursor: k::Term<Int>,
    index: k::Term<Int>,
    next_token: k::Term<Int>,
    interfaces: k::Term<Map<Int, Int>>,
    owners: k::Term<Map<Int, Int>>,
    interface: k::Term<Int>,
    storage: k::Term<List<Int>>,
) -> k::Term<TokenGetterResult> {
    if index >= 0
        && index < list::size(outputs)
        && index < next_token
        && HasBinding(interfaces, index, interface)
        && ValidStorage(storage)
    {
        MatchOutput(list::get(outputs, index), cursor, index, owners, storage)
    } else {
        Result::Disabled()
    }
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::function(total)]
fn MatchOutput(
    output: k::Term<k::KItem>,
    cursor: k::Term<Int>,
    index: k::Term<Int>,
    owners: k::Term<Map<Int, Int>>,
    storage: k::Term<List<Int>>,
) -> k::Term<TokenGetterResult>;

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
k::equations! {
    for MatchOutput;
    #[k::requires(token == index && HasBinding(owners, index, declared_owner) && kequal::eq(declared_storage, storage))]
    match_output: (Output::Token(token, declared_owner, declared_storage), cursor, index, owners, storage) =>
        Result::Advanced(cursor + 1);
    #[k::equation(owise)]
    wrong_output: (_, _, _, _, _) => Result::Disabled();
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "transaction-finalization",
    interleaving_mode = "transaction-loading",
    interleaving_mode = "effect-trace",
    interleaving_mode = "utxo-output-action",
    interleaving_mode = "transaction-execution",
    interleaving_mode = "token-loading",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::function(total)]
fn HasBinding(
    entries: k::Term<Map<Int, k::KItem>>,
    key: k::Term<Int>,
    value: k::Term<k::KItem>,
) -> k::Term<Bool> {
    map::in_keys(key, entries) && kequal::eq(map::get_or_default(entries, key, value), value)
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::function(total)]
pub(crate) fn ValidStorage(storage: k::Term<List<Int>>) -> k::Term<Bool>;

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "coordinator-scheduler"
)))]
k::equations! {
    for ValidStorage;
    four_words: ([a, b, c, d]) => FieldWord(a) && FieldWord(b) && FieldWord(c) && FieldWord(d);
    #[k::equation(owise)]
    wrong_size: (_) => false;
}

#[cfg(not(any(
    interleaving_mode = "utxo-scan",
    interleaving_mode = "token-attach",
    interleaving_mode = "transaction-commitment",
    interleaving_mode = "token-output-tail",
    interleaving_mode = "coordinator-scheduler"
)))]
#[k::function(total)]
fn FieldWord(word: k::Term<Int>) -> k::Term<Bool> {
    word >= -9_223_372_034_707_292_160 && word <= 9_223_372_034_707_292_160
}
