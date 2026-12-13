//! Load one token input during transaction loading.

use crate::{Phase, TransactionPhase, ValidStorage};
use k::builtin::{Int, KSequence, List, kequal};

k::sorts! {
    TokenLoadingCheckpoint;
    TokenInputBinding;
    LoadedTokenOwner;
    TokenLoadingStep: k::KItem;
    TokenLoadingResult;
}

#[k::constructors(sort = TokenInputBinding, result = k::KResult, internal)]
pub enum Input {
    #[k::syntax("#executionOnlyTokenInput")]
    Detached(),
    #[k::syntax("#missingDeclaredTokenInput")]
    Missing(),
    #[k::syntax("#declaredTokenInput({owner}, {storage})")]
    Declared { owner: Int, storage: List<Int> },
}

#[k::constructors(sort = LoadedTokenOwner, result = k::KResult, internal)]
pub enum Owner {
    #[k::syntax("#loadedTokenWithoutOwner")]
    Detached(),
    #[k::syntax("#loadedTokenUtxoOwner({id})")]
    Utxo { id: Int },
}

#[k::constructors(sort = TokenLoadingCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax("#tokenLoadingCheckpoint({phase}, {next_token}, {input})")]
    Before {
        phase: TransactionPhase,
        next_token: Int,
        input: TokenInputBinding,
    },
}

#[k::constructors(sort = TokenLoadingStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#loadTokenStorage({checkpoint}, {interface}, {storage})")]
    Load {
        checkpoint: TokenLoadingCheckpoint,
        interface: Int,
        storage: List<Int>,
    },
}

#[k::constructors(sort = TokenLoadingResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#tokenLoadingPending")]
    Pending(),
    #[k::syntax("#tokenLoadingAdvanced({next_token}, {token}, {interface}, {owner})")]
    Advanced {
        next_token: Int,
        token: Int,
        interface: Int,
        owner: LoadedTokenOwner,
    },
    #[k::syntax("#tokenLoadingDisabled")]
    Disabled(),
}

#[k::configuration]
pub struct TokenLoading {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: TokenLoadingResult,
}

impl TokenLoading {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: TokenLoadingStep) -> Self {
        Self {
            k: k::k![step],
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for TokenLoading;
    apply_loading_step: { k: [step], result: Outcome::Pending() } => { k: [], result: Apply(step) }
        where step: TokenLoadingStep;
}

#[k::end(finished)]
pub fn advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_, _, _, _)), .. }: TokenLoading,
) {
}

#[k::end(finished)]
pub fn disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: TokenLoading,
) {
}

#[k::function(total)]
fn Apply(step: k::Term<TokenLoadingStep>) -> k::Term<TokenLoadingResult>;

k::equations! {
    for Apply;
    #[k::requires(ValidStorage(storage))]
    open_input: (Step::Load(Checkpoint::Before(Phase::Loading(), slot, input), interface, storage)) =>
        LoadInput(input, slot, interface, storage);
    #[k::equation(owise)]
    reject_input: (_) => Outcome::Disabled();
}

#[k::function(total)]
fn LoadInput(
    input: k::Term<TokenInputBinding>,
    slot: k::Term<Int>,
    interface: k::Term<Int>,
    storage: k::Term<List<Int>>,
) -> k::Term<TokenLoadingResult>;

k::equations! {
    for LoadInput;
    detached: (Input::Detached(), slot, interface, _) =>
        Outcome::Advanced(slot + 1, slot, interface, Owner::Detached());
    #[k::requires(kequal::eq(expected, storage))]
    declared: (Input::Declared(owner, expected), slot, interface, storage) =>
        Outcome::Advanced(slot + 1, slot, interface, Owner::Utxo(owner));
    #[k::equation(owise)]
    statement_mismatch: (_, _, _, _) => Outcome::Disabled();
}
