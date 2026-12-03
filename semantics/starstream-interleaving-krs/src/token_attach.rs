//! Token attachment at an established process replay checkpoint.

use crate::{Phase, TransactionPhase};
use k::builtin::{Bool, Int, KSequence, List, Map, list, map};

k::sorts! {
    ReplayResource;
    ReplayHandle;
    AttachmentPhase;
    AttachmentCheckpoint;
    AttachmentStep: k::KItem;
    AttachmentResult;
}

#[k::constructors(sort = ReplayResource, result = k::KResult, internal)]
pub enum Resource {
    #[k::syntax("#attachCoord({id})")]
    Coord { id: Int },
    #[k::syntax("#attachUtxo({id})")]
    Utxo { id: Int },
    #[k::syntax("#attachToken({id})")]
    Token { id: Int },
}

#[k::constructors(sort = ReplayHandle, result = k::KResult, internal)]
pub enum Handle {
    #[k::syntax("#attachHandle({holder}, {handle})")]
    Key { holder: ReplayResource, handle: Int },
}

#[k::constructors(sort = AttachmentPhase, result = k::KResult, internal)]
pub enum Invocation {
    #[k::syntax("#attachExecuting")]
    Executing(),
    #[k::syntax("#attachEffectHandlerExecuting")]
    EffectHandlerExecuting(),
    #[k::syntax("#attachCallEnterPending")]
    CallEnterPending(),
    #[k::syntax("#attachOtherInvocation")]
    Other(),
}

#[k::constructors(sort = AttachmentCheckpoint, result = k::KResult, internal)]
pub enum State {
    #[k::syntax("#attachmentCheckpoint({transaction}, {invocation}, {current}, {call_depth}, {instances}, {effect_depth}, {resolver}, {interfaces}, {owners})")]
    Checkpoint {
        transaction: TransactionPhase,
        invocation: AttachmentPhase,
        current: ReplayResource,
        call_depth: Int,
        instances: List<ReplayResource>,
        effect_depth: Int,
        resolver: Map<ReplayHandle, ReplayResource>,
        interfaces: Map<Int, Int>,
        owners: Map<Int, Int>,
    },
}

#[k::constructors(sort = AttachmentStep, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#replayAttach({checkpoint}, {token}, {destination})")]
    Attach { checkpoint: AttachmentCheckpoint, token: Int, destination: Int },
    #[k::syntax("#replayEnterAttach({checkpoint}, {destination}, {interface})")]
    EnterAttach { checkpoint: AttachmentCheckpoint, destination: Int, interface: Int },
}

#[k::constructors(sort = AttachmentResult, result = k::KResult, internal)]
pub enum Result {
    #[k::syntax("#attachmentPending")]
    Pending(),
    #[k::syntax("#attachmentDisabled")]
    Disabled(),
    #[k::syntax("#attachmentAdvanced({checkpoint})")]
    Advanced { checkpoint: AttachmentCheckpoint },
}

#[k::configuration]
pub struct Attachment {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub result: AttachmentResult,
}

impl Attachment {
    #[k::init]
    pub fn init(#[k::config_var(name = "PGM", main)] step: AttachmentStep) -> Self {
        Self { k: k::k![step], result: Result::Pending() }
    }
}

k::rules! {
    for Attachment;
    attach: { k: [Step::Attach(checkpoint, token, destination)], result: Result::Pending() }
        => { k: [], result: Attach(checkpoint, token, destination) };
    enter_attach: { k: [Step::EnterAttach(checkpoint, destination, interface)], result: Result::Pending() }
        => { k: [], result: EnterAttach(checkpoint, destination, interface) };
}

#[k::end(finished)]
pub fn attachment_advanced(k::cells! { result: k::configuration::Cell(Result::Advanced(_)), .. }: Attachment) {}

#[k::end(finished)]
pub fn attachment_disabled(k::cells! { result: k::configuration::Cell(Result::Disabled()), .. }: Attachment) {}

#[k::function(total)]
fn CanCall(invocation: k::Term<AttachmentPhase>) -> k::Term<Bool>;

k::equations! {
    for CanCall;
    execution: (Invocation::Executing()) => true;
    handler_execution: (Invocation::EffectHandlerExecuting()) => true;
    #[k::equation(owise)]
    cannot_call: (_) => false;
}

#[k::function(total)]
fn Attach(checkpoint: k::Term<AttachmentCheckpoint>, token: k::Term<Int>, destination: k::Term<Int>) -> k::Term<AttachmentResult>;

k::equations! {
    for Attach;
    #[k::requires(depth > 0 && CanCall(invocation) && map::in_keys(Handle::Key(current, token), resolver)
        && map::in_keys(Handle::Key(current, destination), resolver)
        && k::is!(ReplayResource, map::get(resolver, Handle::Key(current, token)))
        && k::is!(ReplayResource, map::get(resolver, Handle::Key(current, destination))))]
    resolve_in_caller: (checkpoint @ State::Checkpoint(Phase::Running(), invocation, current @ Resource::Coord(_), depth, _, _, resolver, _, _), token, destination) =>
        AttachResolved(checkpoint, map::get(resolver, Handle::Key(current, token)), map::get(resolver, Handle::Key(current, destination)));
    #[k::equation(owise)]
    invalid_caller_or_handles: (_, _, _) => Result::Disabled();
}

#[k::function(total)]
fn AttachResolved(checkpoint: k::Term<AttachmentCheckpoint>, token: k::Term<ReplayResource>, owner: k::Term<ReplayResource>) -> k::Term<AttachmentResult>;

k::equations! {
    for AttachResolved;
    #[k::requires(!map::in_keys(token_id, owners))]
    bind_detached_token: (State::Checkpoint(transaction, _, _, depth, instances, _, resolver, interfaces, owners),
        token @ Resource::Token(token_id), Resource::Utxo(owner_id)) =>
        Result::Advanced(State::Checkpoint(transaction, Invocation::CallEnterPending(), token, depth + 1,
            list::concat(instances, list::item(token)), 0, resolver, interfaces, map::update(owners, token_id, owner_id)));
    #[k::equation(owise)]
    wrong_resource_or_owned_token: (_, _, _) => Result::Disabled();
}

#[k::function(total)]
fn EnterAttach(checkpoint: k::Term<AttachmentCheckpoint>, destination: k::Term<Int>, interface: k::Term<Int>) -> k::Term<AttachmentResult>;

k::equations! {
    for EnterAttach;
    #[k::requires(depth > 0 && map::in_keys(token_id, interfaces)
        && k::is!(Int, map::get(interfaces, token_id)) && map::get(interfaces, token_id) == interface
        && map::in_keys(token_id, owners) && k::is!(Int, map::get(owners, token_id)) && !map::in_keys(Handle::Key(current, destination), resolver))]
    bind_callback_destination: (State::Checkpoint(Phase::Running(), Invocation::CallEnterPending(), current @ Resource::Token(token_id),
        depth, instances, effect_depth, resolver, interfaces, owners), destination, interface) =>
        Result::Advanced(State::Checkpoint(Phase::Running(), Invocation::Executing(), current, depth, instances,
            effect_depth, map::update(resolver, Handle::Key(current, destination), Resource::Utxo(map::get(owners, token_id))), interfaces, owners));
    #[k::equation(owise)]
    invalid_callback: (_, _, _) => Result::Disabled();
}
