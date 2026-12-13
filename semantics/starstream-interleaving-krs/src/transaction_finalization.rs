//! Replay transaction completion after the UTXO and token output scans.

use crate::{Phase, TransactionPhase, ValidStorage};
use k::builtin::{Bool, Int, KSequence, List, kequal, list};

k::sorts! {
    FinalizationCheckpoint;
    CompletionToken;
    TransactionEndStep: k::KItem;
    TransactionEndResult;
}

#[k::constructors(sort = FinalizationCheckpoint, result = k::KResult, internal)]
pub enum Checkpoint {
    #[k::syntax(
        "#transactionEndCheckpoint({phase}, {call_stack_empty}, {abi_remaining}, {output_cursor}, {next_utxo}, {next_token}, {coordinator_cursor}, {next_coordinator}, {outputs_seen}, {output_count}, {loaded_methods}, {input_methods})"
    )]
    End {
        phase: TransactionPhase,
        call_stack_empty: Bool,
        abi_remaining: Int,
        output_cursor: Int,
        next_utxo: Int,
        next_token: Int,
        coordinator_cursor: Int,
        next_coordinator: Int,
        outputs_seen: Int,
        output_count: Int,
        loaded_methods: List<List<List<Int>>>,
        input_methods: List<List<List<Int>>>,
    },
}

#[k::constructors(sort = CompletionToken, result = k::KResult, internal)]
pub enum DeclaredToken {
    #[k::syntax("#completionToken({id}, {owner}, {storage})")]
    Token {
        id: Int,
        owner: Int,
        storage: List<Int>,
    },
}

#[k::constructors(sort = TransactionEndStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#finalizeCoordinator({checkpoint})")]
    Coordinator { checkpoint: FinalizationCheckpoint },
    #[k::syntax("#finishTransaction({checkpoint})")]
    Finish { checkpoint: FinalizationCheckpoint },
    #[k::syntax(
        "#transactionComplete({phase}, {next_token}, {input_count}, {input_owners}, {output_utxos}, {output_tokens})"
    )]
    Complete {
        phase: TransactionPhase,
        next_token: Int,
        input_count: Int,
        input_owners: List<Int>,
        output_utxos: List<Int>,
        output_tokens: List<CompletionToken>,
    },
}

#[k::constructors(sort = TransactionEndResult, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#transactionEndPending")]
    Pending(),
    #[k::syntax("#transactionEndAdvanced({phase}, {coordinator_cursor})")]
    Advanced {
        phase: TransactionPhase,
        coordinator_cursor: Int,
    },
    #[k::syntax("#transactionEndComplete")]
    Complete(),
    #[k::syntax("#transactionEndDisabled")]
    Disabled(),
}

#[k::configuration]
pub struct TransactionFinalization {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: TransactionEndResult,
}

impl TransactionFinalization {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: TransactionEndStep) -> Self {
        Self {
            k: k::k![step],
            result: Outcome::Pending(),
        }
    }
}

k::rules! {
    for TransactionFinalization;
    apply_end_step: { k: [step], result: Outcome::Pending() }
        => { k: [], result: Apply(step) }
        where step: TransactionEndStep;
}

#[k::end(finished)]
pub fn advanced(
    k::cells! { result: k::configuration::Cell(Outcome::Advanced(_, _)), .. }: TransactionFinalization,
) {
}

#[k::end(finished)]
pub fn complete(
    k::cells! { result: k::configuration::Cell(Outcome::Complete()), .. }: TransactionFinalization,
) {
}

#[k::end(finished)]
pub fn disabled(
    k::cells! { result: k::configuration::Cell(Outcome::Disabled()), .. }: TransactionFinalization,
) {
}

#[k::function(total)]
fn Apply(step: k::Term<TransactionEndStep>) -> k::Term<TransactionEndResult>;

k::equations! {
    for Apply;

    #[k::requires(output == next_utxo + next_token && coordinator < next_coordinator)]
    finalize_coordinator: (Step::Coordinator(Checkpoint::End(Phase::Running(), true, 0,
        output, next_utxo, next_token, coordinator, next_coordinator, _, _, _, _))) =>
        Outcome::Advanced(Phase::Running(), coordinator + 1);

    #[k::requires(output == next_utxo + next_token && coordinator == next_coordinator && seen == declared
        && kequal::eq(loaded, inputs))]
    finish_transaction: (Step::Finish(Checkpoint::End(Phase::Running(), true, 0,
        output, next_utxo, next_token, coordinator, next_coordinator, seen, declared, loaded, inputs))) =>
        Outcome::Advanced(Phase::Finished(), coordinator);

    #[k::requires(next_token == list::size(output_tokens) && ValidInputOwners(input_owners, input_count)
        && ValidTokenOutputs(output_tokens, 0, output_utxos))]
    transaction_complete: (Step::Complete(Phase::Finished(), next_token, input_count,
        input_owners, output_utxos, output_tokens)) => Outcome::Complete();

    #[k::equation(owise)]
    rejected_end_step: (_) => Outcome::Disabled();
}

#[k::function(total)]
fn ValidInputOwners(owners: k::Term<List<Int>>, input_count: k::Term<Int>) -> k::Term<Bool>;

k::equations! {
    for ValidInputOwners;
    no_input_owners: ([], _) => true;
    valid_input_owner: ([owner, owners @ ..], input_count) =>
        0 <= owner && owner < input_count && ValidInputOwners(owners, input_count);
}

#[k::function(total)]
fn ValidTokenOutputs(
    tokens: k::Term<List<CompletionToken>>,
    ordinal: k::Term<Int>,
    utxos: k::Term<List<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for ValidTokenOutputs;
    no_output_tokens: ([], _, _) => true;
    valid_output_token: ([DeclaredToken::Token(id, owner, storage), tokens @ ..], ordinal, utxos) =>
        id == ordinal && ValidStorage(storage) && list::contains(owner, utxos)
            && ValidTokenOutputs(tokens, ordinal + 1, utxos);
}
