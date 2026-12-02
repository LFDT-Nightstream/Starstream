//! Validate live inputs and commit a decoded transaction atomically.

use crate::snapshot::{Origin, Output, OutputSnapshot};
use crate::{OutputRef, Reference};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, Set, kequal, list, map, set, string};

k::sorts! {
    Submission: k::KItem;
    ApplyStep: k::KItem;
    LiveOutput;
    SubmissionResult;
    SpendResult;
}

#[k::constructors(sort = Submission, result = k::KResult)]
pub enum Transaction {
    #[k::syntax("submit({digest}, {inputs}, {outputs}, {genesisAuthorized})")]
    Submit {
        digest: Bytes,
        inputs: List<OutputRef>,
        outputs: List<OutputSnapshot>,
        genesis_authorized: Bool,
    },
}

#[k::constructors(sort = LiveOutput, result = k::KResult)]
pub enum Live {
    #[k::syntax("liveOutput({coroutine}, {output})")]
    Output { coroutine: OutputRef, output: OutputSnapshot },
}

#[k::constructors(sort = ApplyStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#applyTransaction({digest}, {outputs}, {decision})")]
    Apply { digest: Bytes, outputs: List<OutputSnapshot>, decision: SubmissionResult },
}

#[k::constructors(sort = SubmissionResult, result = k::KResult, internal)]
pub enum Decision {
    #[k::syntax("#submissionAccepted({live}, {tips})")]
    Accepted { live: Map<OutputRef, LiveOutput>, tips: Map<OutputRef, OutputRef> },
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
    pub published: Map<Bytes, List<OutputSnapshot>>,
    #[k::cell]
    pub live: Map<OutputRef, LiveOutput>,
    #[k::cell]
    pub tips: Map<OutputRef, OutputRef>,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub reason: string::String,
}

impl LedgerSubmit {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] submission: Submission,
        #[k::config_var(name = "PUBLISHED", default = map::empty())] published: Map<Bytes, List<OutputSnapshot>>,
        #[k::config_var(name = "LIVE", default = map::empty())] live: Map<OutputRef, LiveOutput>,
        #[k::config_var(name = "TIPS", default = map::empty())] tips: Map<OutputRef, OutputRef>,
    ) -> Self {
        Self { k: k::k![submission], published, live, tips, outcome: "pending", reason: "" }
    }
}

k::rules! {
    for LedgerSubmit;

    plan_submission: {
        k: [Transaction::Submit(digest, inputs, outputs, admin)], published, live, tips,
    } => {
        k: [Control::Apply(digest, outputs, PlanSubmission(digest, inputs, outputs, admin, published, live, tips))],
    };

    commit_submission: {
        k: [Control::Apply(digest, outputs, Decision::Accepted(updated_live, updated_tips))],
        live: _, tips: _, published, outcome: _,
    } => {
        k: [], live: updated_live, tips: updated_tips,
        published: map::update(published, digest, outputs), outcome: "accepted",
    };

    reject_submission: {
        k: [Control::Apply(_, _, Decision::Rejected(error))], outcome: _, reason: _,
    } => { k: [], outcome: "rejected", reason: error };
}

#[k::end(finished)]
pub fn accepted(
    k::cells! { outcome: k::configuration::Cell("accepted"), .. }: LedgerSubmit,
) {}

#[k::end(refused)]
pub fn rejected(
    reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell("rejected"), reason: k::configuration::Cell(reason), .. }: LedgerSubmit,
) -> k::Term<string::String> {
    reason
}

#[k::function(partial, internal)]
pub fn PlanSubmission(
    digest: k::Term<Bytes>, inputs: k::Term<List<OutputRef>>, outputs: k::Term<List<OutputSnapshot>>,
    admin: k::Term<Bool>, published: k::Term<Map<Bytes, List<OutputSnapshot>>>,
    live: k::Term<Map<OutputRef, LiveOutput>>, tips: k::Term<Map<OutputRef, OutputRef>>,
) -> k::Term<SubmissionResult> {
    if list::size(inputs) == 0 {
        Decision::Rejected("inputs-empty")
    } else if set::size(set::from_list(inputs)) != list::size(inputs) {
        Decision::Rejected("input-duplicate")
    } else if !UniqueContinuations(outputs, 0, set::empty()) {
        Decision::Rejected("output-input-duplicate")
    } else if map::in_keys(digest, published) {
        Decision::Rejected("already-exists")
    } else {
        PlanOutputs(digest, outputs, 0, ResolveInputs(inputs, 0, admin, Spending::Resolved([], live, tips)))
    }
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
    reused_input: (Output::Snapshot(_, _, _, _, _, Origin::Continued(input)), outputs, index, seen) =>
        !set::contains(input, seen) && UniqueContinuations(outputs, index, set::union(seen, set::item(input)));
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

#[k::function(total, internal)]
pub fn RemoveOutput(
    reference: k::Term<OutputRef>, input: k::Term<LiveOutput>, state: k::Term<SpendResult>,
) -> k::Term<SpendResult>;

k::equations! {
    for ResolveInputs;
    rejected: (_, _, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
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
    spend_input: (reference, Live::Output(coroutine, output), Spending::Resolved(spent, live, tips)) =>
        Spending::Resolved(list::concat(spent, list::item(Live::Output(coroutine, output))),
            map::remove(live, reference), map::remove(tips, coroutine));
    earlier_rejection: (_, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
}

#[k::function(partial, internal)]
pub fn PlanOutputs(
    digest: k::Term<Bytes>, outputs: k::Term<List<OutputSnapshot>>, index: k::Term<Int>, state: k::Term<SpendResult>,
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
    rejected: (_, _, _, Spending::Rejected(reason)) => Decision::Rejected(reason);
    #[k::requires(index < list::size(outputs))]
    next_output: (digest, outputs, index, Spending::Resolved(spent, live, tips)) =>
        PlanOutputs(digest, outputs, index + 1,
            AddOutput(Reference::Transaction(digest, index), list::get(outputs, index), Spending::Resolved(spent, live, tips)));
    #[k::requires(index == list::size(outputs))]
    all_outputs: (_, outputs, index, Spending::Resolved(_, live, tips)) => Decision::Accepted(live, tips);
}

k::equations! {
    for AddOutput;
    create_coroutine: (reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::New()), state) =>
        WriteOutput(reference, reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::New()), state);
    #[k::requires(input >= 0 && input < list::size(spent))]
    continue_coroutine: (reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::Continued(input)),
        Spending::Resolved(spent, live, tips)) =>
        ContinueOutput(reference, Output::Snapshot(contract, instance, methods, storage, modules, Origin::Continued(input)),
            list::get(spent, input), Spending::Resolved(spent, live, tips));
    #[k::requires(input < 0 || input >= list::size(spent))]
    unknown_continued_input: (_, Output::Snapshot(_, _, _, _, _, Origin::Continued(input)), Spending::Resolved(spent, _, _)) =>
        Spending::Rejected("output-input-not-found");
}

k::equations! {
    for ContinueOutput;
    continued_identity: (reference, Output::Snapshot(contract, instance, methods, storage, modules, origin),
        Live::Output(coroutine, Output::Snapshot(prior_contract, prior_instance, _, _, _, _)), state) =>
        if kequal::eq(contract, prior_contract) && string::eq(instance, prior_instance) {
            WriteOutput(reference, coroutine, Output::Snapshot(contract, instance, methods, storage, modules, origin), state)
        } else {
            Spending::Rejected("output-coroutine-mismatch")
        };
}

k::equations! {
    for WriteOutput;
    publish_live_tip: (reference, coroutine, output, Spending::Resolved(spent, live, tips)) =>
        Spending::Resolved(spent, map::update(live, reference, Live::Output(coroutine, output)), map::update(tips, coroutine, reference));
    earlier_rejection: (_, _, _, Spending::Rejected(reason)) => Spending::Rejected(reason);
}
