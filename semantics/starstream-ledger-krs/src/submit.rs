//! Validate live inputs and commit a decoded transaction atomically.

use crate::block::{Action, LedgerAction};
pub use crate::live::{Live, LiveOutput, TokenId, TokenRef};
use crate::nonce::{NonceCoverage, NonceFreshness};
use crate::reference::{ReferenceError, SnapshotError, ValidDigest};
use crate::snapshot::{Origin, Output, OutputSnapshot, OutputToken, Token, TokenSource};
use crate::transaction::{Published, PublishedTransaction, TransactionEvent};
use crate::{OutputRef, Reference};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, Set, kequal, list, map, set, string};

k::sorts! {
    Submission: k::KItem;
    ApplyStep: k::KItem;
    SubmissionResult;
    SpendResult;
}

#[k::constructors(sort = Submission, result = k::KResult)]
pub enum Transaction {
    #[k::syntax("submit({digest}, {inputs}, {outputs}, {events}, {nonces}, {required_signers})")]
    Submit {
        digest: Bytes,
        inputs: List<OutputRef>,
        outputs: List<OutputSnapshot>,
        events: List<TransactionEvent>,
        nonces: Map<Bytes, Int>,
        required_signers: Set<Int>,
    },
}

#[k::constructors(sort = ApplyStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#applyTransaction({digest}, {transaction}, {decision})")]
    Apply { digest: Bytes, transaction: PublishedTransaction, decision: SubmissionResult },
}

#[k::constructors(sort = SubmissionResult, result = k::KResult, internal)]
pub enum Decision {
    #[k::syntax("#submissionAccepted({live}, {tips}, {tokens})")]
    Accepted {
        live: Map<OutputRef, LiveOutput>,
        tips: Map<OutputRef, OutputRef>,
        tokens: Map<TokenRef, OutputRef>,
    },
    #[k::syntax("#submissionRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::constructors(sort = SpendResult, result = k::KResult, internal)]
pub enum Spending {
    #[k::syntax("#inputsResolved({spent}, {live}, {tips})")]
    Resolved {
        spent: List<LiveOutput>,
        live: Map<OutputRef, LiveOutput>,
        tips: Map<OutputRef, OutputRef>,
    },
    #[k::syntax("#inputRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::configuration]
pub struct LedgerSubmit {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub published: Map<Bytes, PublishedTransaction>,
    #[k::cell]
    pub live: Map<OutputRef, LiveOutput>,
    #[k::cell]
    pub tips: Map<OutputRef, OutputRef>,
    #[k::cell]
    pub tokens: Map<TokenRef, OutputRef>,
    #[k::cell(name = "accountNonces")]
    pub account_nonces: Map<Bytes, Int>,
    #[k::cell]
    pub blocks: List<LedgerAction>,
    #[k::cell]
    pub signers: List<Bytes>,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub reason: string::String,
}

impl LedgerSubmit {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] submission: Submission,
        #[k::config_var(name = "PUBLISHED", default = map::empty())] published: Map<Bytes, PublishedTransaction>,
        #[k::config_var(name = "LIVE", default = map::empty())] live: Map<OutputRef, LiveOutput>,
        #[k::config_var(name = "TIPS", default = map::empty())] tips: Map<OutputRef, OutputRef>,
        #[k::config_var(name = "TOKENS", default = map::empty())] tokens: Map<TokenRef, OutputRef>,
        #[k::config_var(name = "ACCOUNT_NONCES", default = map::empty())] account_nonces: Map<Bytes, Int>,
        #[k::config_var(name = "BLOCKS", default = [])] blocks: List<LedgerAction>,
        #[k::config_var(name = "SIGNERS", default = [])] signers: List<Bytes>,
    ) -> Self {
        Self { k: k::k![submission], published, live, tips, tokens, account_nonces, blocks, signers, outcome: "pending", reason: "" }
    }
}

k::rules! {
    for LedgerSubmit;

    plan_submission: {
        k: [Transaction::Submit(digest, inputs, outputs, events, nonces, required_signers)],
        published, live, tips, tokens, account_nonces, signers,
    } => {
        k: [Control::Apply(digest, Published::Contents(inputs, outputs, events, nonces, required_signers),
            PlanSubmission(digest, inputs, outputs, nonces, required_signers, signers,
                published, live, tips, tokens, account_nonces))],
    };

    commit_submission: {
        k: [Control::Apply(digest, transaction @ Published::Contents(_, _, _, nonces, _),
            Decision::Accepted(updated_live, updated_tips, updated_tokens))],
        live: _, tips: _, tokens: _, published, account_nonces, blocks, outcome: _,
    } => {
        k: [], live: updated_live, tips: updated_tips, tokens: updated_tokens,
        published: map::update(published, digest, transaction), account_nonces: map::update_all(account_nonces, nonces),
        blocks: list::concat(blocks, list::item(Action::Submitted(digest))),
        outcome: "accepted",
    };

    reject_submission: {
        k: [Control::Apply(_, _, Decision::Rejected(error))], outcome: _, reason: _,
    } => { k: [], outcome: "rejected", reason: error };
}

#[k::end(finished)]
pub fn accepted(
    k::cells! { k: k::configuration::KCell(), outcome: k::configuration::Cell("accepted"), .. }: LedgerSubmit,
) {}

#[k::end(refused)]
pub fn rejected(
    reason: k::Term<string::String>,
    k::cells! { k: k::configuration::KCell(), outcome: k::configuration::Cell("rejected"), reason: k::configuration::Cell(reason), .. }: LedgerSubmit,
) -> k::Term<string::String> {
    reason
}

#[k::function(partial, internal)]
pub fn PlanSubmission(
    digest: k::Term<Bytes>, inputs: k::Term<List<OutputRef>>, outputs: k::Term<List<OutputSnapshot>>,
    nonces: k::Term<Map<Bytes, Int>>, required_signers: k::Term<Set<Int>>,
    signers: k::Term<List<Bytes>>, published: k::Term<Map<Bytes, PublishedTransaction>>,
    live: k::Term<Map<OutputRef, LiveOutput>>, tips: k::Term<Map<OutputRef, OutputRef>>,
    tokens: k::Term<Map<TokenRef, OutputRef>>, account_nonces: k::Term<Map<Bytes, Int>>,
) -> k::Term<SubmissionResult> {
    if !ValidDigest(digest) {
        Decision::Rejected("invalid-transaction-digest")
    } else if set::size(required_signers) != 0 {
        Decision::Rejected("input-unauthorized")
    } else if !string::eq(NonceCoverage(signers, nonces), "") {
        Decision::Rejected(NonceCoverage(signers, nonces))
    } else if !string::eq(InputWidths(inputs, 0), "") {
        Decision::Rejected(InputWidths(inputs, 0))
    } else if !string::eq(OutputWidths(outputs, 0), "") {
        Decision::Rejected(OutputWidths(outputs, 0))
    } else if set::size(set::from_list(inputs)) != list::size(inputs) {
        Decision::Rejected("input-duplicate")
    } else if !UniqueContinuations(outputs, 0, set::empty()) {
        Decision::Rejected("output-input-duplicate")
    } else if !UniqueMints(OutputTokens(outputs), set::empty()) {
        Decision::Rejected("token-mint-duplicate")
    } else if map::in_keys(digest, published) {
        Decision::Rejected("already-exists")
    } else if !string::eq(NonceFreshness(signers, nonces, account_nonces, 0), "") {
        Decision::Rejected(NonceFreshness(signers, nonces, account_nonces, 0))
    } else {
        PlanOutputs(digest, inputs, outputs, tokens, 0, ResolveInputs(inputs, 0, Spending::Resolved([], live, tips)))
    }
}

#[k::function(partial)]
fn InputWidths(inputs: k::Term<List<OutputRef>>, index: k::Term<Int>) -> k::Term<string::String>;

k::equations! {
    for InputWidths;
    #[k::requires(index == list::size(inputs))]
    all_references_valid: (inputs, index) => "";
    #[k::requires(index < list::size(inputs))]
    validate_reference: (inputs, index) =>
        ReferenceWidth(inputs, index, ReferenceError(list::get(inputs, index)));
}

#[k::function(partial)]
fn ReferenceWidth(
    inputs: k::Term<List<OutputRef>>, index: k::Term<Int>, error: k::Term<string::String>,
) -> k::Term<string::String> {
    if string::eq(error, "") { InputWidths(inputs, index + 1) } else { error }
}

#[k::function(partial)]
fn OutputWidths(outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>) -> k::Term<string::String>;

k::equations! {
    for OutputWidths;
    #[k::requires(index == list::size(outputs))]
    all_snapshots_valid: (outputs, index) => "";
    #[k::requires(index < list::size(outputs))]
    validate_snapshot: (outputs, index) =>
        SnapshotWidth(outputs, index, SnapshotError(list::get(outputs, index)));
}

#[k::function(partial)]
fn SnapshotWidth(
    outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>, error: k::Term<string::String>,
) -> k::Term<string::String> {
    if string::eq(error, "") { OutputWidths(outputs, index + 1) } else { error }
}

#[k::function(partial, internal)]
pub fn UniqueContinuations(
    outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>, seen: k::Term<Set<Int>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn InspectContinuation(
    output: k::Term<OutputSnapshot>, outputs: k::Term<List<OutputSnapshot>>,
    index: k::Term<Int>, seen: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for UniqueContinuations;
    #[k::requires(index < list::size(outputs))]
    inspect_next: (outputs, index, seen) => InspectContinuation(list::get(outputs, index), outputs, index + 1, seen);
    #[k::requires(index == list::size(outputs))]
    all_checked: (outputs, index, _) => true;
}

k::equations! {
    for InspectContinuation;
    fresh: (Output::Snapshot(_, _, _, _, _, Origin::New(), _), outputs, index, seen) =>
        UniqueContinuations(outputs, index, seen);
    #[k::requires(set::contains(input, seen))]
    duplicate_input: (Output::Snapshot(_, _, _, _, _, Origin::Continued(input), _), _, _, seen) => false;
    #[k::requires(!set::contains(input, seen))]
    unique_input: (Output::Snapshot(_, _, _, _, _, Origin::Continued(input), _), outputs, index, seen) =>
        UniqueContinuations(outputs, index, set::union(seen, set::item(input)));
}

#[k::function(partial, internal)]
pub fn ResolveInputs(
    inputs: k::Term<List<OutputRef>>, index: k::Term<Int>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(partial, internal)]
pub fn Spend(reference: k::Term<OutputRef>, state: k::Term<SpendResult>) -> k::Term<SpendResult>;

#[k::function(total, internal)]
pub fn RemoveOutput(
    reference: k::Term<OutputRef>, input: k::Term<LiveOutput>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

k::equations! {
    for ResolveInputs;
    rejected_input_plan: (_, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
    #[k::requires(index < list::size(inputs))]
    next_input: (inputs, index, Spending::Resolved(spent, live, tips)) =>
        ResolveInputs(inputs, index + 1, Spend(list::get(inputs, index), Spending::Resolved(spent, live, tips)));
    #[k::requires(index == list::size(inputs))]
    all_inputs: (inputs, index, Spending::Resolved(spent, live, tips)) => Spending::Resolved(spent, live, tips);
}

k::equations! {
    for Spend;
    #[k::requires(!map::in_keys(reference, live))]
    absent_input: (reference, Spending::Resolved(_, live, _)) =>
        Spending::Rejected("input-not-found");
    #[k::requires(map::in_keys(reference, live))]
    live_input: (reference, Spending::Resolved(spent, live, tips)) =>
        RemoveOutput(reference, map::get(live, reference), Spending::Resolved(spent, live, tips));
}

k::equations! {
    for RemoveOutput;
    spend_input: (reference, Live::Unspent(coroutine, output), Spending::Resolved(spent, live, tips)) =>
        Spending::Resolved(list::concat(spent, list::item(Live::Unspent(coroutine, output))),
            map::remove(live, reference), map::remove(tips, coroutine));
    failed_before_remove: (_, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
}

#[k::function(partial, internal)]
pub fn PlanOutputs(
    digest: k::Term<Bytes>, inputs: k::Term<List<OutputRef>>, outputs: k::Term<List<OutputSnapshot>>,
    tokens: k::Term<Map<TokenRef, OutputRef>>, index: k::Term<Int>, state: k::Term<SpendResult>,
) -> k::Term<SubmissionResult>;

#[k::function(partial, internal)]
pub fn AddOutput(
    reference: k::Term<OutputRef>, output: k::Term<OutputSnapshot>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(partial, internal)]
pub fn ContinueOutput(
    reference: k::Term<OutputRef>, output: k::Term<OutputSnapshot>, prior: k::Term<LiveOutput>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(total, internal)]
pub fn WriteOutput(
    reference: k::Term<OutputRef>, coroutine: k::Term<OutputRef>, output: k::Term<OutputSnapshot>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

k::equations! {
    for PlanOutputs;
    rejected_output_plan: (_, _, _, _, _, Spending::Rejected(reason)) => Decision::Rejected(reason);
    #[k::requires(index < list::size(outputs))]
    next_output: (digest, inputs, outputs, tokens, index, Spending::Resolved(spent, live, tips)) =>
        PlanOutputs(digest, inputs, outputs, tokens, index + 1,
            AddOutput(Reference::Transaction(digest, index), list::get(outputs, index), Spending::Resolved(spent, live, tips)));
    #[k::requires(index == list::size(outputs))]
    all_outputs: (digest, inputs, outputs, tokens, index, Spending::Resolved(spent, live, tips)) =>
        AdmitTokens(digest, outputs, SpentTokens(inputs, spent, map::empty()), live, tips, tokens);
}

k::equations! {
    for AddOutput;
    create_coroutine: (reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::New(), tokens), state) =>
        WriteOutput(reference, reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::New(), tokens), state);
    #[k::requires(input >= 0 && input < list::size(spent))]
    continue_coroutine: (reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::Continued(input), tokens),
        Spending::Resolved(spent, live, tips)) =>
        ContinueOutput(reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::Continued(input), tokens),
            list::get(spent, input), Spending::Resolved(spent, live, tips));
    #[k::requires(input < 0 || input >= list::size(spent))]
    unknown_continued_input: (_, Output::Snapshot(_, _, _, _, _, Origin::Continued(input), _), Spending::Resolved(spent, _, _)) =>
        Spending::Rejected("output-input-not-found");
}

k::equations! {
    for ContinueOutput;
    #[k::requires(kequal::eq(contract, prior_contract) && string::eq(instance, prior_instance))]
    continued_identity: (reference, Output::Snapshot(contract, instance, methods, storage, modules, origin, tokens),
        Live::Unspent(coroutine, Output::Snapshot(prior_contract, prior_instance, _, _, _, _, _)), state) =>
        WriteOutput(reference, coroutine, Output::Snapshot(contract, instance, methods, storage, modules, origin, tokens), state);
    #[k::requires(!kequal::eq(contract, prior_contract) || !string::eq(instance, prior_instance))]
    mismatched_continuation: (_, Output::Snapshot(contract, instance, _, _, _, _, _),
        Live::Unspent(_, Output::Snapshot(prior_contract, prior_instance, _, _, _, _, _)), _) =>
        Spending::Rejected("output-coroutine-mismatch");
}

k::equations! {
    for WriteOutput;
    publish_live_tip: (reference, coroutine, output, Spending::Resolved(spent, live, tips)) =>
        Spending::Resolved(spent, map::update(live, reference, Live::Unspent(coroutine, output)), map::update(tips, coroutine, reference));
    failed_before_publish: (_, _, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
}

#[k::function(total)]
fn OutputTokens(outputs: k::Term<List<OutputSnapshot>>) -> k::Term<List<OutputToken>>;

k::equations! {
    for OutputTokens;
    no_output_tokens: ([]) => [];
    output_tokens: ([Output::Snapshot(_, _, _, _, _, _, tokens), rest @ ..]) => list::concat(tokens, OutputTokens(rest));
}

#[k::function(total)]
fn UniqueMints(tokens: k::Term<List<OutputToken>>, seen: k::Term<Set<Int>>) -> k::Term<Bool>;

k::equations! {
    for UniqueMints;
    all_mints_unique: ([], _) => true;
    skip_carried_token: ([Token::Attached(_, _, _, TokenSource::Carried(_, _)), rest @ ..], seen) => UniqueMints(rest, seen);
    minted_token: ([Token::Attached(_, _, _, TokenSource::Minted(index)), rest @ ..], seen) =>
        !set::contains(index, seen) && UniqueMints(rest, set::union(seen, set::item(index)));
}

#[k::function(total)]
fn TokenIdOf(digest: k::Term<Bytes>, token: k::Term<OutputToken>) -> k::Term<TokenRef>;

k::equations! {
    for TokenIdOf;
    minted_token_id: (digest, Token::Attached(_, _, _, TokenSource::Minted(index))) => TokenId::Id(digest, index);
    carried_token_id: (_, Token::Attached(_, _, _, TokenSource::Carried(transaction, index))) =>
        TokenId::Id(transaction, index);
}

#[k::function(partial)]
fn SpentTokens(
    inputs: k::Term<List<OutputRef>>, spent: k::Term<List<LiveOutput>>, held: k::Term<Map<TokenRef, OutputToken>>,
) -> k::Term<Map<TokenRef, OutputToken>>;

k::equations! {
    for SpentTokens;
    all_spent_tokens: ([], [], held) => held;
    spent_input_tokens: ([Reference::Transaction(digest, _), inputs @ ..],
        [Live::Unspent(_, Output::Snapshot(_, _, _, _, _, _, tokens)), spent @ ..], held) =>
        SpentTokens(inputs, spent, HeldTokens(digest, tokens, held));
}

#[k::function(total)]
fn HeldTokens(
    digest: k::Term<Bytes>, tokens: k::Term<List<OutputToken>>, held: k::Term<Map<TokenRef, OutputToken>>,
) -> k::Term<Map<TokenRef, OutputToken>>;

k::equations! {
    for HeldTokens;
    all_held: (_, [], held) => held;
    hold_token: (digest, [token, rest @ ..], held) =>
        HeldTokens(digest, rest, map::update(held, TokenIdOf(digest, token), token));
}

#[k::function(partial)]
fn AdmitTokens(
    digest: k::Term<Bytes>, outputs: k::Term<List<OutputSnapshot>>, spent: k::Term<Map<TokenRef, OutputToken>>,
    live: k::Term<Map<OutputRef, LiveOutput>>, tips: k::Term<Map<OutputRef, OutputRef>>,
    tokens: k::Term<Map<TokenRef, OutputRef>>,
) -> k::Term<SubmissionResult> {
    AdmitCarriedTokens(OutputTokens(outputs), spent, live, tips,
        IndexTokens(digest, outputs, 0, live, map::remove_all(tokens, map::keys(spent))))
}

#[k::function(partial)]
fn AdmitCarriedTokens(
    tokens: k::Term<List<OutputToken>>, available: k::Term<Map<TokenRef, OutputToken>>,
    live: k::Term<Map<OutputRef, LiveOutput>>, tips: k::Term<Map<OutputRef, OutputRef>>,
    index: k::Term<Map<TokenRef, OutputRef>>,
) -> k::Term<SubmissionResult>;

k::equations! {
    for AdmitCarriedTokens;
    #[k::requires(map::size(available) == 0)]
    all_tokens_carried: ([], available, live, tips, index) => Decision::Accepted(live, tips, index);
    #[k::requires(map::size(available) > 0)]
    input_tokens_dropped: ([], available, _, _, _) => Decision::Rejected("input-tokens-dropped");
    skip_minted_token: ([Token::Attached(_, _, _, TokenSource::Minted(_)), rest @ ..], available, live, tips, index) =>
        AdmitCarriedTokens(rest, available, live, tips, index);
    #[k::requires(!map::in_keys(TokenId::Id(transaction, id), available))]
    token_unavailable: ([Token::Attached(_, _, _, TokenSource::Carried(transaction, id)), ..], available, _, _, _) =>
        Decision::Rejected("token-unavailable");
    #[k::requires(map::in_keys(TokenId::Id(transaction, id), available)
        && SameToken(contract, instance, map::get(available, TokenId::Id(transaction, id))))]
    carry_token: ([Token::Attached(contract, instance, _, TokenSource::Carried(transaction, id)), rest @ ..],
        available, live, tips, index) =>
        AdmitCarriedTokens(rest, map::remove(available, TokenId::Id(transaction, id)), live, tips, index);
    #[k::requires(map::in_keys(TokenId::Id(transaction, id), available)
        && !SameToken(contract, instance, map::get(available, TokenId::Id(transaction, id))))]
    token_mismatch: ([Token::Attached(contract, instance, _, TokenSource::Carried(transaction, id)), ..], available, _, _, _) =>
        Decision::Rejected("token-mismatch");
}

#[k::function(total)]
fn SameToken(
    contract: k::Term<Bytes>, instance: k::Term<string::String>, token: k::Term<OutputToken>,
) -> k::Term<Bool>;

k::equations! {
    for SameToken;
    same_token: (contract, instance, Token::Attached(held_contract, held_instance, _, _)) =>
        kequal::eq(contract, held_contract) && string::eq(instance, held_instance);
}

#[k::function(partial)]
fn IndexTokens(
    digest: k::Term<Bytes>, outputs: k::Term<List<OutputSnapshot>>, position: k::Term<Int>,
    live: k::Term<Map<OutputRef, LiveOutput>>, index: k::Term<Map<TokenRef, OutputRef>>,
) -> k::Term<Map<TokenRef, OutputRef>>;

k::equations! {
    for IndexTokens;
    all_tokens_indexed: (_, [], _, _, index) => index;
    index_output_tokens: (digest, [Output::Snapshot(_, _, _, _, _, _, tokens), rest @ ..], position, live, index) =>
        IndexTokens(digest, rest, position + 1, live,
            IndexHeld(digest, tokens, Coroutine(map::get(live, Reference::Transaction(digest, position))), index));
}

#[k::function(total)]
fn Coroutine(output: k::Term<LiveOutput>) -> k::Term<OutputRef>;

k::equations! {
    for Coroutine;
    live_coroutine: (Live::Unspent(coroutine, _)) => coroutine;
}

#[k::function(total)]
fn IndexHeld(
    digest: k::Term<Bytes>, tokens: k::Term<List<OutputToken>>, coroutine: k::Term<OutputRef>,
    index: k::Term<Map<TokenRef, OutputRef>>,
) -> k::Term<Map<TokenRef, OutputRef>>;

k::equations! {
    for IndexHeld;
    all_held_indexed: (_, [], _, index) => index;
    index_held_token: (digest, [token, rest @ ..], coroutine, index) =>
        IndexHeld(digest, rest, coroutine, map::update(index, TokenIdOf(digest, token), coroutine));
}
