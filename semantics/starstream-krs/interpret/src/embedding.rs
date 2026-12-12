//! Enter checked resource members directly from the embedding.

use crate::configuration::{
    AvailableHandle, Control, GuestOutcome, Interpret, InterpreterControl, Outcome, Request,
};
use crate::image::{
    AggregateType, HasDeclaration, HasHostMember, LinkedDeclaration, LinkedEntry,
    LookupDeclaration, Program, RuntimeValue, ValueData, ValueType,
};
use crate::runtime::invocation::ValidArguments;
use crate::runtime::observation::Event;
use crate::runtime::snapshot::{NextIdentity, ResourceViews, ValidStorage};
use crate::runtime::token::TokenState;
use crate::runtime::utxo::{FreshResource, Instance, Lifecycle, MethodAvailable, Resource};
use crate::runtime::{Environment, Step, Target};
use k::builtin::{Bool, Int, List, Map, Set, bool, kequal, list, map, set, string};
use starstream_typed_ast::call::{DeclId, DeclKind, DeclarationId};
use starstream_typed_ast::structural_type::StructuralType;

k::sorts! { HostTerminalCheckpoint; HostTerminalReading; }

#[k::constructors(sort = HostTerminalCheckpoint, result = k::KResult)]
pub enum Terminal {
    #[k::syntax("#terminalCheckpoint({resource}, {storage})")]
    Checkpoint {
        resource: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
    },
}

#[k::constructors(sort = HostTerminalReading, result = k::KResult, internal)]
pub enum TerminalReading {
    #[k::syntax("#observedTerminal({completion}, {handle}, {checkpoint})")]
    Observed {
        completion: Int,
        handle: Int,
        checkpoint: HostTerminalCheckpoint,
    },
}

#[k::constructors(sort = InterpreterControl, result = k::KResult)]
enum ResourceCall {
    #[k::syntax("#constructFromHost({member}, {target}, {arguments})")]
    Construct {
        member: LinkedDeclaration,
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#callFromHost({member}, {target}, {handle}, {arguments})")]
    Invoke {
        member: LinkedDeclaration,
        target: DeclarationId,
        handle: Int,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#hostConstructionComplete({handle}, {resource})")]
    Constructed {
        handle: Int,
        resource: DeclarationId,
    },
    #[k::syntax("#hostMethodComplete({handle}, {result})")]
    MethodComplete { handle: Int, result: ValueType },
    #[k::syntax("#saveResourceCall({handle}, {result})")]
    SaveResult { handle: Int, result: GuestOutcome },
}

#[k::function(partial)]
fn ValidConstructor(
    member: k::Term<LinkedDeclaration>,
    arguments: k::Term<List<RuntimeValue>>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn ValidMethod(
    member: k::Term<LinkedDeclaration>,
    handle: k::Term<Int>,
    arguments: k::Term<List<RuntimeValue>>,
    instances: k::Term<Map<Int, Instance>>,
    tokens: k::Term<Map<Int, TokenState>>,
    retained: k::Term<Set<Int>>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn HostReceiver(
    member: k::Term<LinkedDeclaration>,
    id: k::Term<Int>,
    owner: k::Term<DeclarationId>,
    instances: k::Term<Map<Int, Instance>>,
    retained: k::Term<Set<Int>>,
) -> k::Term<Bool> {
    if map::in_keys(id, instances) {
        HostReceiverState(
            member,
            map::get(instances, id),
            owner,
            set::contains(id, retained),
        )
    } else {
        false
    }
}

#[k::function(total)]
fn HostReceiverState(
    member: k::Term<LinkedDeclaration>,
    instance: k::Term<Instance>,
    owner: k::Term<DeclarationId>,
    retained: k::Term<Bool>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn ValidTerminalRestore(
    image: k::Term<Program>,
    modules: k::Term<Set<string::String>>,
    checkpoint: k::Term<HostTerminalCheckpoint>,
) -> k::Term<Bool>;

#[k::function(partial)]
fn CanRestoreTerminal(
    image: k::Term<Program>,
    modules: k::Term<Set<string::String>>,
    instances: k::Term<Map<Int, Instance>>,
    handle: k::Term<Int>,
    checkpoint: k::Term<HostTerminalCheckpoint>,
) -> k::Term<Bool> {
    bool::and(
        AvailableHandle(handle, instances),
        ValidTerminalRestore(image, modules, checkpoint),
    )
}

#[k::function(partial)]
fn ValidTerminalStorage(
    entry: k::Term<LinkedDeclaration>,
    storage: k::Term<Map<string::String, RuntimeValue>>,
) -> k::Term<Bool>;

#[k::function(total)]
fn ObserveTerminal(
    instance: k::Term<Instance>,
    handle: k::Term<Int>,
    completion: k::Term<Int>,
    previous: k::Term<List<HostTerminalReading>>,
) -> k::Term<List<HostTerminalReading>>;

k::equations! {
    for ValidConstructor;
    checked_constructor_arguments: (LinkedEntry::Member(_, _, parameters, _, _), arguments, instances, tokens) =>
        ValidArguments(parameters, arguments, instances, tokens);
}

k::equations! {
    for ValidMethod;
    checked_method_arguments: (member @ LinkedEntry::Member(owner, _, parameters, _, _), handle, arguments, instances, tokens, retained) =>
        bool::and(HostReceiver(member, handle, owner, instances, retained),
            ValidArguments(parameters, arguments, instances, tokens));
}

k::equations! {
    for HostReceiverState;
    // Terminal inspection is explicitly privileged by retention. Live calls
    // share the same suspended capability check as guest calls.
    retained_terminal_type: (_, Resource::LinkedInstance(resource, _, Lifecycle::Retired()), owner, retained) =>
        bool::and(kequal::eq(resource, owner), retained);
    #[k::equation(owise)]
    active_receiver: (member, instance, owner, _) => MethodAvailable(member, owner, instance);
}

k::equations! {
    for ValidTerminalRestore;
    #[k::requires(set::contains(module, modules) && HasDeclaration(image, resource))]
    resolve_terminal_owner: (image, modules, Terminal::Checkpoint(resource @ DeclId::Declared(module, DeclKind::Utxo(), _), storage)) =>
        ValidTerminalStorage(LookupDeclaration(image, resource), storage);
    #[k::equation(owise)]
    inaccessible_terminal_owner: (_, _, _) => false;
}

k::equations! {
    for ValidTerminalStorage;
    resource_storage: (LinkedEntry::Resource(fields, _), storage) => ValidStorage(storage, fields);
}

k::equations! {
    for ObserveTerminal;
    record_terminal_storage: (Resource::LinkedInstance(resource, storage, Lifecycle::Retired()), handle, completion, previous) =>
        list::concat(previous, list::item(TerminalReading::Observed(completion, handle, Terminal::Checkpoint(resource, storage))));
    #[k::equation(owise)]
    skip_active_checkpoint: (_, _, _, previous) => previous;
}

k::rules! {
    for Interpret;

    #[k::requires(HasHostMember(image, host_modules, target, DeclKind::Constructor()))]
    select_host_constructor: {
        k: [Control::Next()], image, host_modules,
        invocations: [Request::ConstructResource(target, arguments), rest @ ..],
    } => {
        k: [ResourceCall::Construct(LookupDeclaration(image, target), target, arguments), Control::Next()],
        invocations: rest,
    };
    #[k::requires(!HasHostMember(image, host_modules, target, DeclKind::Constructor()))]
    unknown_host_constructor: {
        k: [Control::Next()], image, host_modules, invocations: [Request::ConstructResource(target, _), ..],
        outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "unknown-host-constructor",
        guest_outcome: Outcome::Refused("unknown-host-constructor"),
    };
    #[k::requires(ValidConstructor(LinkedEntry::Member(resource, name, parameters, result, body), arguments, instances, tokens))]
    enter_host_constructor: {
        k: [ResourceCall::Construct(LinkedEntry::Member(resource, name, parameters, result, body), target, arguments), ..],
        image, instances, tokens, next_identity: id, instance_events, retained_host_handles,
    } => {
        k: [Step::Execute(Target::Utxo(id), body, Environment::Activation(arguments, map::empty())),
            ResourceCall::Constructed(id, resource), ..],
        instances: map::update(instances, id, FreshResource(resource, LookupDeclaration(image, resource))),
        next_identity: id + 1,
        retained_host_handles: set::union(retained_host_handles, set::item(id)),
        instance_events: list::concat(instance_events, list::item(Event::Enter(Target::Utxo(id), target, arguments))),
    };
    #[k::requires(!ValidConstructor(member, arguments, instances, tokens))]
    invalid_host_constructor: {
        k: [ResourceCall::Construct(member, _, arguments), Control::Next()], instances, tokens,
        outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-host-constructor",
        guest_outcome: Outcome::Refused("invalid-host-constructor"),
    };
    retire_returned_host_constructor: {
        k: [Step::Returned(Target::Utxo(id), AggregateType::Unit(), ValueData::Unit()),
            ResourceCall::Constructed(id, resource), ..],
    } => { k: [Step::RetiringConstructor(id), ResourceCall::Constructed(id, resource), ..] };
    host_constructor_returned: {
        k: [ResourceCall::Constructed(id, resource), Control::Next()], instances, next_identity,
    } => {
        k: [ResourceCall::SaveResult(id, Outcome::Returned(
            AggregateType::Resource(resource), ValueData::Handle(id, resource), ResourceViews(instances, next_identity))),
            Control::Next()],
    };

    #[k::requires(HasHostMember(image, host_modules, target, DeclKind::Method()))]
    select_host_method: {
        k: [Control::Next()], image, host_modules,
        invocations: [Request::CallResourceMethod(handle, target, arguments), rest @ ..],
    } => {
        k: [ResourceCall::Invoke(LookupDeclaration(image, target), target, handle, arguments), Control::Next()],
        invocations: rest,
    };
    #[k::requires(!HasHostMember(image, host_modules, target, DeclKind::Method()))]
    unknown_host_method: {
        k: [Control::Next()], image, host_modules, invocations: [Request::CallResourceMethod(_, target, _), ..],
        outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "unknown-host-method",
        guest_outcome: Outcome::Refused("unknown-host-method"),
    };
    #[k::requires(ValidMethod(LinkedEntry::Member(owner, name, parameters, result, body), handle, arguments, instances, tokens, retained_host_handles))]
    enter_host_method: {
        k: [ResourceCall::Invoke(LinkedEntry::Member(owner, name, parameters, result, body), target, handle, arguments), ..],
        instances, tokens, instance_events, retained_host_handles,
    } => {
        k: [Step::Execute(Target::Utxo(handle), body, Environment::Activation(arguments, map::empty())),
            ResourceCall::MethodComplete(handle, result), ..],
        retained_host_handles: set::union(retained_host_handles, set::item(handle)),
        instance_events: list::concat(instance_events, list::item(Event::Enter(Target::Utxo(handle), target, arguments))),
    };
    #[k::requires(!ValidMethod(member, handle, arguments, instances, tokens, retained_host_handles))]
    invalid_host_method: {
        k: [ResourceCall::Invoke(member, _, handle, arguments), Control::Next()], instances, tokens, retained_host_handles,
        outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-host-method",
        guest_outcome: Outcome::Refused("invalid-host-method"),
    };
    #[k::requires(id == handle && kequal::eq(StructuralType(ty), StructuralType(declared)))]
    host_method_returned: {
        k: [Step::Returned(Target::Utxo(id), ty, value), ResourceCall::MethodComplete(handle, declared), Control::Next()],
        instances, next_identity, instance_events,
    } => {
        k: [ResourceCall::SaveResult(handle, Outcome::Returned(declared, value, ResourceViews(instances, next_identity))), Control::Next()],
        instance_events: list::concat(instance_events, list::item(Event::Return(Target::Utxo(id), ty, value))),
    };
    #[k::requires(id == handle && !kequal::eq(StructuralType(ty), StructuralType(declared)))]
    inconsistent_method_result: {
        k: [Step::Returned(Target::Utxo(id), ty, _), ResourceCall::MethodComplete(handle, declared), Control::Next()],
        outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-host-method-result",
        guest_outcome: Outcome::Refused("invalid-host-method-result"),
    };

    discard_trapping_construction: {
        k: [Step::Trapped(), ResourceCall::Constructed(_, _), ..],
    } => {
        k: [Step::Trapped(), ..],
    };
    discard_trapping_method: {
        k: [Step::Trapped(), ResourceCall::MethodComplete(_, _), ..],
    } => {
        k: [Step::Trapped(), ..],
    };
    #[k::requires(CanRestoreTerminal(image, host_modules, instances, handle, checkpoint))]
    restore_terminal_host_resource: {
        k: [Control::Next()], image, host_modules, instances, retained_host_handles, next_identity,
        invocations: [Request::RestoreTerminalResource(handle, checkpoint @ Terminal::Checkpoint(resource, storage)), rest @ ..],
    } => {
        instances: map::update(instances, handle, Resource::LinkedInstance(resource, storage, Lifecycle::Retired())),
        retained_host_handles: set::union(retained_host_handles, set::item(handle)),
        next_identity: NextIdentity(next_identity, handle),
        invocations: rest,
    };
    #[k::requires(!CanRestoreTerminal(image, host_modules, instances, handle, checkpoint))]
    refuse_terminal_host_resource: {
        k: [Control::Next()], image, host_modules, instances,
        invocations: [Request::RestoreTerminalResource(handle, checkpoint), ..],
        outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-host-terminal-checkpoint",
        guest_outcome: Outcome::Refused("invalid-host-terminal-checkpoint"),
    };
    record_host_return: {
        k: [ResourceCall::SaveResult(handle, result), Control::Next()], instances,
        guest_outcome: _, resource_call_results: completed, host_terminal_readings,
    } => {
        k: [Control::Next()], guest_outcome: result,
        resource_call_results: list::concat(completed, list::item(result)),
        host_terminal_readings: ObserveTerminal(map::get(instances, handle), handle, list::size(completed), host_terminal_readings),
    };
}
