//! Validate live inputs and commit a decoded transaction atomically.

use crate::block::{Action, LedgerAction};
pub use crate::live::{Live, LiveOutput};
use crate::nonce::{NonceCoverage, NonceFreshness};
use crate::reference::{ReferenceError, SnapshotError, ValidDigest};
use crate::snapshot::{Origin, Output, OutputSnapshot};
use crate::transaction::{Published, PublishedTransaction, TransactionEvent};
use crate::{Coroutine, Identity, NativeId, OutputRef, Reference};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, Set, bytes, kequal, list, map, set, string};

k::sorts! {
    Submission: k::KItem;
    ApplyStep: k::KItem;
    SubmissionResult;
    SpendResult;
    OutputIdentities;
}

/// The expected creation seed is derived from the authenticated nonce map
/// outside this decoded model. The native comparator verifies that derivation.
#[k::constructors(sort = OutputIdentities, result = k::KResult)]
pub enum Identities {
    #[k::syntax("byReference")]
    ByReference(),
    #[k::syntax("suppliedIds({seed}, {ids})")]
    Supplied { seed: Bytes, ids: List<NativeId> },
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
    #[k::syntax("#submissionAccepted({live}, {tips})")]
    Accepted { live: Map<OutputRef, LiveOutput>, tips: Map<Coroutine, OutputRef> },
    #[k::syntax("#submissionRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::constructors(sort = SpendResult, result = k::KResult, internal)]
pub enum Spending {
    #[k::syntax("#inputsResolved({spent}, {live}, {tips})")]
    Resolved {
        spent: List<LiveOutput>,
        live: Map<OutputRef, LiveOutput>,
        tips: Map<Coroutine, OutputRef>,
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
    pub tips: Map<Coroutine, OutputRef>,
    #[k::cell(name = "accountNonces")]
    pub account_nonces: Map<Bytes, Int>,
    #[k::cell]
    pub blocks: List<LedgerAction>,
    #[k::cell]
    pub identities: OutputIdentities,
    #[k::cell]
    pub signers: List<Bytes>,
    #[k::cell]
    pub admin: Bytes,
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
        #[k::config_var(name = "TIPS", default = map::empty())] tips: Map<Coroutine, OutputRef>,
        #[k::config_var(name = "ACCOUNT_NONCES", default = map::empty())] account_nonces: Map<Bytes, Int>,
        #[k::config_var(name = "BLOCKS", default = [])] blocks: List<LedgerAction>,
        #[k::config_var(name = "IDENTITIES", default = Identities::ByReference())] identities: OutputIdentities,
        #[k::config_var(name = "SIGNERS", default = [])] signers: List<Bytes>,
        #[k::config_var(name = "ADMIN", default = bytes::empty())] admin: Bytes,
    ) -> Self {
        Self { k: k::k![submission], published, live, tips, account_nonces, blocks, identities, signers, admin, outcome: "pending", reason: "" }
    }
}

k::rules! {
    for LedgerSubmit;

    plan_submission: {
        k: [Transaction::Submit(digest, inputs, outputs, events, nonces, required_signers)],
        published, live, tips, account_nonces, signers, admin, identities,
    } => {
        k: [Control::Apply(digest, Published::Contents(inputs, outputs, events, nonces, required_signers),
            PlanSubmission(digest, inputs, outputs, nonces, required_signers, signers, admin,
                published, live, tips, account_nonces, identities))],
    };

    commit_submission: {
        k: [Control::Apply(digest, transaction @ Published::Contents(_, _, _, nonces, _),
            Decision::Accepted(updated_live, updated_tips))],
        live: _, tips: _, published, account_nonces, blocks, outcome: _,
    } => {
        k: [], live: updated_live, tips: updated_tips,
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
    signers: k::Term<List<Bytes>>, admin: k::Term<Bytes>, published: k::Term<Map<Bytes, PublishedTransaction>>,
    live: k::Term<Map<OutputRef, LiveOutput>>, tips: k::Term<Map<Coroutine, OutputRef>>,
    account_nonces: k::Term<Map<Bytes, Int>>, identities: k::Term<OutputIdentities>,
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
    } else if !ValidIdentities(identities, outputs) {
        Decision::Rejected("output-coroutine-invalid")
    } else if map::in_keys(digest, published) {
        Decision::Rejected("already-exists")
    } else if !string::eq(NonceFreshness(signers, nonces, account_nonces, 0), "") {
        Decision::Rejected(NonceFreshness(signers, nonces, account_nonces, 0))
    } else {
        PlanOutputs(digest, outputs, identities, 0, ResolveInputs(inputs, 0,
            set::contains(admin, set::from_list(signers)), Spending::Resolved([], live, tips)))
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
    fresh: (Output::Snapshot(_, _, _, _, _, Origin::New()), outputs, index, seen) =>
        UniqueContinuations(outputs, index, seen);
    #[k::requires(set::contains(input, seen))]
    duplicate_input: (Output::Snapshot(_, _, _, _, _, Origin::Continued(input)), _, _, seen) => false;
    #[k::requires(!set::contains(input, seen))]
    unique_input: (Output::Snapshot(_, _, _, _, _, Origin::Continued(input)), outputs, index, seen) =>
        UniqueContinuations(outputs, index, set::union(seen, set::item(input)));
}

#[k::function(partial, internal)]
pub fn ResolveInputs(
    inputs: k::Term<List<OutputRef>>, index: k::Term<Int>, admin: k::Term<Bool>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(partial, internal)]
pub fn Spend(
    reference: k::Term<OutputRef>, admin: k::Term<Bool>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(total, internal)]
pub fn Authorized(reference: k::Term<OutputRef>, admin: k::Term<Bool>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn RemoveOutput(
    reference: k::Term<OutputRef>, input: k::Term<LiveOutput>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

k::equations! {
    for ResolveInputs;
    rejected_input_plan: (_, _, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
    #[k::requires(index < list::size(inputs))]
    next_input: (inputs, index, admin, Spending::Resolved(spent, live, tips)) =>
        ResolveInputs(inputs, index + 1, admin, Spend(list::get(inputs, index), admin, Spending::Resolved(spent, live, tips)));
    #[k::requires(index == list::size(inputs))]
    all_inputs: (inputs, index, _, Spending::Resolved(spent, live, tips)) => Spending::Resolved(spent, live, tips);
}

k::equations! {
    for Spend;
    #[k::requires(!map::in_keys(reference, live))]
    absent_input: (reference, _, Spending::Resolved(_, live, _)) =>
        Spending::Rejected("input-not-found");
    #[k::requires(map::in_keys(reference, live) && !Authorized(reference, admin))]
    unauthorized_input: (reference, admin, Spending::Resolved(_, live, _)) =>
        Spending::Rejected("input-unauthorized");
    #[k::requires(map::in_keys(reference, live) && Authorized(reference, admin))]
    live_input: (reference, admin, Spending::Resolved(spent, live, tips)) =>
        RemoveOutput(reference, map::get(live, reference), Spending::Resolved(spent, live, tips));
}

k::equations! {
    for Authorized;
    genesis: (Reference::Genesis(_), admin) => admin;
    transaction: (Reference::Transaction(_, _), _) => true;
}

k::equations! {
    for RemoveOutput;
    spend_input: (reference, Live::Unspent(coroutine, output), Spending::Resolved(spent, live, tips)) =>
        Spending::Resolved(list::concat(spent, list::item(Live::Unspent(coroutine, output))),
            map::remove(live, reference), map::remove(tips, coroutine));
}

#[k::function(partial, internal)]
pub fn PlanOutputs(
    digest: k::Term<Bytes>, outputs: k::Term<List<OutputSnapshot>>, identities: k::Term<OutputIdentities>, index: k::Term<Int>, state: k::Term<SpendResult>,
) -> k::Term<SubmissionResult>;

#[k::function(partial, internal)]
pub fn AddOutput(
    identities: k::Term<OutputIdentities>, index: k::Term<Int>, reference: k::Term<OutputRef>, output: k::Term<OutputSnapshot>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(partial, internal)]
pub fn ContinueOutput(
    identities: k::Term<OutputIdentities>, index: k::Term<Int>, reference: k::Term<OutputRef>, output: k::Term<OutputSnapshot>, prior: k::Term<LiveOutput>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

#[k::function(partial, internal)]
pub fn WriteOutput(
    reference: k::Term<OutputRef>, coroutine: k::Term<Coroutine>, output: k::Term<OutputSnapshot>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

k::equations! {
    for PlanOutputs;
    rejected_output_plan: (_, _, _, _, Spending::Rejected(reason)) => Decision::Rejected(reason);
    #[k::requires(index < list::size(outputs))]
    next_output: (digest, outputs, identities, index, Spending::Resolved(spent, live, tips)) =>
        PlanOutputs(digest, outputs, identities, index + 1,
            AddOutput(identities, index, Reference::Transaction(digest, index), list::get(outputs, index), Spending::Resolved(spent, live, tips)));
    #[k::requires(index == list::size(outputs))]
    all_outputs: (_, outputs, _, index, Spending::Resolved(_, live, tips)) => Decision::Accepted(live, tips);
}

k::equations! {
    for AddOutput;
    create_coroutine: (identities, index, reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::New()), state) =>
        WriteOutput(reference, FreshId(identities, index, reference), Output::Snapshot(contract, instance, methods, storage, modules, Origin::New()), state);
    #[k::requires(input < list::size(spent))]
    continue_coroutine: (identities, index, reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::Continued(input)),
        Spending::Resolved(spent, live, tips)) =>
        ContinueOutput(identities, index, reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::Continued(input)),
            list::get(spent, input), Spending::Resolved(spent, live, tips));
    #[k::equation(owise)]
    unknown_continued_input: (_, _, _, Output::Snapshot(_, _, _, _, _, Origin::Continued(_)), Spending::Resolved(_, _, _)) =>
        Spending::Rejected("output-input-not-found");
}

k::equations! {
    for ContinueOutput;
    #[k::requires(kequal::eq(contract, prior_contract) && string::eq(instance, prior_instance) && SameId(identities, index, coroutine))]
    continued_identity: (identities, index, reference, Output::Snapshot(contract, instance, methods, storage, modules, origin),
        Live::Unspent(coroutine, Output::Snapshot(prior_contract, prior_instance, _, _, _, _)), state) =>
        WriteOutput(reference, coroutine, Output::Snapshot(contract, instance, methods, storage, modules, origin), state);
    #[k::equation(owise)]
    mismatched_continuation: (_, _, _, _, _, _) => Spending::Rejected("output-coroutine-mismatch");
}

k::equations! {
    for WriteOutput;
    publish_live_tip: (reference, coroutine, output, Spending::Resolved(spent, live, tips)) =>
        Spending::Resolved(spent, map::update(live, reference, Live::Unspent(coroutine, output)), map::update(tips, coroutine, reference));
}

#[k::function(partial)]
fn ValidIdentities(
    identities: k::Term<OutputIdentities>, outputs: k::Term<List<OutputSnapshot>>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn CheckIdentities(
    seed: k::Term<Bytes>, ids: k::Term<List<NativeId>>,
    outputs: k::Term<List<OutputSnapshot>>, created: k::Term<Set<Int>>,
) -> k::Term<Bool>;

k::equations! {
    for ValidIdentities;
    symbolic_ids: (Identities::ByReference(), _) => true;
    concrete_ids: (Identities::Supplied(seed, ids), outputs) =>
        ValidDigest(seed) && CheckIdentities(seed, ids, outputs, set::empty());
}

k::equations! {
    for CheckIdentities;
    all_ids: (_, [], [], _) => true;
    check_fresh_id: (seed, [Identity::Id(actual, index), rest @ ..],
        [Output::Snapshot(_, _, _, _, _, Origin::New()), outputs @ ..], created) =>
        kequal::eq(seed, actual) && crate::reference::ValidIndex(index)
            && !set::contains(index, created)
            && CheckIdentities(seed, rest, outputs, set::union(created, set::item(index)));
    check_continued_id: (seed, [Identity::Id(actual, index), rest @ ..],
        [Output::Snapshot(_, _, _, _, _, Origin::Continued(_)), outputs @ ..], created) =>
        ValidDigest(actual) && crate::reference::ValidIndex(index)
            && CheckIdentities(seed, rest, outputs, created);
    #[k::equation(owise)]
    wrong_id_count: (_, _, _, _) => false;
}

#[k::function(partial)]
fn FreshId(
    identities: k::Term<OutputIdentities>, index: k::Term<Int>, reference: k::Term<OutputRef>,
) -> k::Term<Coroutine>;

#[k::function(partial)]
fn SameId(
    identities: k::Term<OutputIdentities>, index: k::Term<Int>, coroutine: k::Term<Coroutine>,
) -> k::Term<Bool>;

k::equations! {
    for FreshId;
    created_here: (Identities::ByReference(), _, reference) => reference;
    native_creation: (Identities::Supplied(_, ids), index, _) => list::get(ids, index);
}

k::equations! {
    for SameId;
    inherited_identity: (Identities::ByReference(), _, _) => true;
    supplied_identity: (Identities::Supplied(_, ids), index, coroutine) =>
        kequal::eq(list::get(ids, index), coroutine);
}
