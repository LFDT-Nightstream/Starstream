//! UTXO storage and the yield, resume, and retirement transitions.

use super::observation::Event;
use super::{Activation, Destination, DestinationKind, Environment, Receiver, Step, Target};
use crate::guest::Guest;
use crate::image::{
    AggregateType, Application, Arguments, Capabilities, Code, EvaluatedValue, HasDeclaration,
    HasMethod, Instruction, LinkedDeclaration, LinkedEntry, LookupDeclaration, RuntimeValue,
    ValueData, ZeroStorage,
};
use k::builtin::{Bool, Int, List, Map, kequal, list, map, string};
use starstream_typed_ast::call::{Callee, DeclId, DeclKind, DeclarationId};

k::sorts! {
    Instance;
    Status;
    Suspension;
    MemberInvocation: k::KItem;
}

#[k::constructors(sort = Instance, result = k::KResult, internal)]
pub enum Resource {
    #[k::syntax("#linkedInstance({resource}, {storage}, {status})")]
    LinkedInstance {
        resource: DeclarationId,
        storage: Map<string::String, RuntimeValue>,
        status: Status,
    },
}

#[k::constructors(sort = Status, result = k::KResult, internal)]
pub enum Lifecycle {
    #[k::syntax("#running")]
    Running(),
    #[k::syntax("#suspended({frame})")]
    Suspended { frame: Suspension },
    #[k::syntax("#retired")]
    Retired(),
}

#[k::constructors(sort = Suspension, result = k::KResult, internal)]
pub enum Frame {
    #[k::syntax("#continuation({point}, {methods}, {body}, {activation})")]
    Continuation {
        point: Int,
        methods: Capabilities,
        body: Code,
        activation: Activation,
    },
}

#[k::constructors(sort = MemberInvocation, result = k::KResult, internal)]
pub enum Invoke {
    #[k::syntax(
        "#invokeMember({caller}, {member}, {target}, {handle}, {values}, {destination}, {activation})"
    )]
    Method {
        caller: Receiver,
        member: LinkedDeclaration,
        target: DeclarationId,
        handle: RuntimeValue,
        values: List<RuntimeValue>,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax(
        "#invokeConstructor({caller}, {member}, {target}, {values}, {destination}, {activation})"
    )]
    Constructor {
        caller: Receiver,
        member: LinkedDeclaration,
        target: DeclarationId,
        values: List<RuntimeValue>,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#finishUtxoResume({id})")]
    FinishResume { id: Int },
}

#[k::function(partial, internal)]
pub fn ReadField(
    instance: k::Term<Instance>,
    field: k::Term<string::String>,
) -> k::Term<RuntimeValue>;

#[k::function(partial, internal)]
pub fn WriteField(
    instance: k::Term<Instance>,
    field: k::Term<string::String>,
    value: k::Term<RuntimeValue>,
) -> k::Term<Instance>;

#[k::function(total, internal)]
pub fn SetStatus(instance: k::Term<Instance>, status: k::Term<Status>) -> k::Term<Instance>;

#[k::function(partial, internal)]
pub fn SuspendedFrame(instance: k::Term<Instance>) -> k::Term<Suspension>;

#[k::function(partial, internal)]
pub fn KnownLiveResource(
    instances: k::Term<Map<Int, Instance>>,
    id: k::Term<Int>,
    declared: k::Term<DeclarationId>,
) -> k::Term<Bool> {
    if map::in_keys(id, instances) {
        MatchesLiveResource(map::get(instances, id), declared)
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn MatchesLiveResource(
    instance: k::Term<Instance>,
    declared: k::Term<DeclarationId>,
) -> k::Term<Bool>;

k::equations! {
    for MatchesLiveResource;
    exact_live_resource: (Resource::LinkedInstance(resource, _, Lifecycle::Suspended(_)), declared) => kequal::eq(resource, declared);
    #[k::equation(owise)]
    no_live_resource: (_, _) => false;
}

#[k::function(total, internal)]
pub fn MethodAvailable(
    member: k::Term<LinkedDeclaration>,
    handle_type: k::Term<DeclarationId>,
    instance: k::Term<Instance>,
) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn DeclaredMethod(
    image: k::Term<crate::image::Program>,
    target: k::Term<DeclarationId>,
    values: k::Term<List<RuntimeValue>>,
) -> k::Term<Bool> {
    HasDeclaration(image, target) && list::size(values) > 0
}

#[k::function(partial, internal)]
pub fn AvailableResourceMethod(
    member: k::Term<LinkedDeclaration>,
    resource: k::Term<DeclarationId>,
    instances: k::Term<Map<Int, Instance>>,
    id: k::Term<Int>,
) -> k::Term<Bool> {
    if map::in_keys(id, instances) {
        MethodAvailable(member, resource, map::get(instances, id))
    } else {
        false
    }
}

#[k::function(partial, internal)]
pub fn AdvertisesAbi(
    instances: k::Term<Map<Int, Instance>>,
    id: k::Term<Int>,
    resource: k::Term<DeclarationId>,
    required: k::Term<List<string::String>>,
) -> k::Term<Bool> {
    if map::in_keys(id, instances) {
        SuspendedAdvertisesAbi(map::get(instances, id), resource, required)
    } else {
        false
    }
}

#[k::function(partial, internal)]
pub fn SuspendedAdvertisesAbi(
    instance: k::Term<Instance>,
    resource: k::Term<DeclarationId>,
    required: k::Term<List<string::String>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn HasAbiMethods(
    methods: k::Term<Capabilities>,
    required: k::Term<List<string::String>>,
    index: k::Term<Int>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn CheckAdvertisedMethods(
    member_matches: k::Term<Bool>,
    methods: k::Term<Capabilities>,
    required: k::Term<List<string::String>>,
    next: k::Term<Int>,
) -> k::Term<Bool> {
    if member_matches {
        HasAbiMethods(methods, required, next)
    } else {
        false
    }
}

k::equations! {
    for SuspendedAdvertisesAbi;
    suspended_abi_probe: (Resource::LinkedInstance(declared, _, Lifecycle::Suspended(Frame::Continuation(_, methods, _, _))),
        resource, required) => CheckAdvertisedMethods(kequal::eq(declared, resource), methods, required, 0);
    #[k::equation(owise)]
    unavailable_abi_probe: (_, _, _) => false;
}

k::equations! {
    for HasAbiMethods;
    #[k::requires(index < list::size(required))]
    next_required_method: (methods, required, index) =>
        CheckAdvertisedMethods(HasMethod(methods, list::get(required, index)), methods, required, index + 1);
    #[k::requires(index == list::size(required))]
    all_required_methods: (_, required, index) => true;
}

#[k::function(partial, internal)]
pub fn AbiMethodTarget(
    resource: k::Term<DeclarationId>,
    name: k::Term<string::String>,
) -> k::Term<DeclarationId>;

k::equations! {
    for AbiMethodTarget;
    concrete_method_for_handle: (DeclId::Declared(module, DeclKind::Utxo(), owner), name) =>
        DeclId::Declared(module, DeclKind::Method(), string::concat(owner, string::concat("::", name)));
}

#[k::function(partial, internal)]
pub fn FreshResource(
    resource: k::Term<DeclarationId>,
    entry: k::Term<LinkedDeclaration>,
) -> k::Term<Instance>;

k::equations! {
    for ReadField;
    read_linked_field: (Resource::LinkedInstance(_, storage, _), field) => map::get(storage, field);
}

k::equations! {
    for WriteField;
    write_linked_field: (Resource::LinkedInstance(resource, storage, status), field, value) =>
        Resource::LinkedInstance(resource, map::update(storage, field, value), status);
}

k::equations! {
    for SetStatus;
    update_linked_status: (Resource::LinkedInstance(resource, storage, _), status) =>
        Resource::LinkedInstance(resource, storage, status);
}

k::equations! {
    for SuspendedFrame;
    saved_linked_frame: (Resource::LinkedInstance(_, _, Lifecycle::Suspended(frame))) => frame;
}

#[k::function(total)]
fn IsRetiredResource(instance: k::Term<Instance>) -> k::Term<Bool>;

k::equations! {
    for IsRetiredResource;
    linked_retirement: (Resource::LinkedInstance(_, _, Lifecycle::Retired())) => true;
    #[k::equation(owise)]
    other_lifecycle: (_) => false;
}

k::equations! {
    for FreshResource;
    initialize: (resource, LinkedEntry::Resource(fields, _)) =>
        Resource::LinkedInstance(resource, ZeroStorage(fields), Lifecycle::Running());
}

k::equations! {
    for MethodAvailable;
    available: (LinkedEntry::Member(owner, name, _, _, _), handle_type,
            Resource::LinkedInstance(resource, _, Lifecycle::Suspended(Frame::Continuation(_, methods, _, _)))) =>
        kequal::eq(owner, resource) && kequal::eq(handle_type, resource) && HasMethod(methods, name);
    #[k::equation(owise)]
    unavailable: (_, _, _) => false;
}

k::rules! {
    for Guest;
    use DestinationKind::Write;
    use Environment::Activation;
    use EvaluatedValue::Value;
    use Frame::Continuation;
    use Instruction::{RestorePreparedWhile, RestoreWhile, Resume, Retire, Store, Suspend};
    use Lifecycle::{Retired, Running, Suspended};
    use Step::{Evaluate, Execute, ResumeFrom};
    use Target::Utxo;

    evaluate_storage_value: {
        k: [Execute(receiver, Store(field, operand, next), activation), ..],
    } => {
        k: [Step::Resolve(receiver, operand, Write(field, next), activation), ..],
    };
    write_instance_storage: {
        k: [Evaluate(Utxo(id), Value(value), Write(field, next), activation), ..], instances, instance_events,
    } => {
        k: [Execute(Utxo(id), next, activation), ..],
        instances: map::update(instances, id, WriteField(map::get(instances, id), field, value)),
        instance_events: list::concat(instance_events, list::item(Event::Write(id, field, value))),
    };

    // Capture only the active loop frames above the construction or resume boundary.
    suspend_in_while: {
        k: [Execute(Utxo(id), Suspend(point, methods, suffix), activation),
            Step::NextWhile(condition, body, next), ..],
    } => {
        k: [Execute(Utxo(id), Suspend(point, methods, RestoreWhile(suffix, condition, body, next)), activation), ..],
    };
    suspend_in_prepared_while: {
        k: [Execute(Utxo(id), Suspend(point, methods, suffix), activation),
            Step::NextPreparedWhile(test, slot, body, next), ..],
    } => {
        k: [Execute(Utxo(id), Suspend(point, methods, RestorePreparedWhile(suffix, test, slot, body, next)), activation), ..],
    };
    #[k::rule(owise)]
    suspend_instance: {
        k: [Execute(Utxo(id), Suspend(point, methods, next), activation), ..], instances, instance_events,
    } => {
        k: [..], instances: map::update(instances, id,
            SetStatus(map::get(instances, id), Suspended(Continuation(point, methods, next, activation)))),
        instance_events: list::concat(instance_events, list::item(Event::Suspend(id, point, methods))),
    };
    #[k::requires(!IsRetiredResource(map::get(instances, id)))]
    resume_instance: {
        k: [Execute(Utxo(id), Resume(), _), ..], instances,
    } => {
        k: [ResumeFrom(id, SuspendedFrame(map::get(instances, id))), Invoke::FinishResume(id), ..],
        instances: map::update(instances, id, SetStatus(map::get(instances, id), Running())),
    };
    #[k::requires(IsRetiredResource(map::get(instances, id)))]
    refuse_resume_without_suspension: {
        k: [Execute(Utxo(id), Resume(), _), ..], instances,
    } => { k: [Step::SignalTrap(Utxo(id), "unavailable-resource-continuation"), ..] };
    restore_activation: {
        k: [ResumeFrom(id, Continuation(_, _, next, saved)), ..],
    } => { k: [Execute(Utxo(id), next, saved), ..] };
    retire_instruction: {
        k: [Execute(Utxo(id), Retire(), _), ..],
    } => { k: [Step::RetiringConstructor(id), ..] };
    retire_returned_constructor: {
        k: [Step::Returned(Utxo(id), AggregateType::Unit(), ValueData::Unit()),
            completion @ Step::CollectResource(_, id, _, _, _), ..],
    } => { k: [Step::RetiringConstructor(id), completion, ..] };
    retire_returned_continuation: {
        k: [Step::Returned(Utxo(id), AggregateType::Unit(), ValueData::Unit()),
            Invoke::FinishResume(id), ..],
    } => { k: [Step::RetiringConstructor(id), Invoke::FinishResume(id), ..] };
    retire_through_while: {
        k: [Step::RetiringConstructor(id), Step::NextWhile(_, _, _), ..],
    } => { k: [Step::RetiringConstructor(id), ..] };
    retire_through_prepared_while: {
        k: [Step::RetiringConstructor(id), Step::NextPreparedWhile(_, _, _, _), ..],
    } => { k: [Step::RetiringConstructor(id), ..] };
    #[k::rule(owise)]
    retire_instance: {
        k: [Step::RetiringConstructor(id), ..], instances, instance_events,
    } => {
        k: [..], instances: map::update(instances, id, SetStatus(map::get(instances, id), Retired())),
        instance_events: list::concat(instance_events, list::item(Event::Retire(id))),
    };

    #[k::requires(HasDeclaration(image, target))]
    resolve_constructor: {
        k: [Step::Apply(caller, Application::Call(Callee::Constructor(target), _), Arguments::End(),
            values, destination, activation), ..], image,
    } => {
        k: [Invoke::Constructor(caller, LookupDeclaration(image, target), target, values, destination, activation), ..],
    };
    #[k::requires(!HasDeclaration(image, target))]
    missing_constructor: {
        k: [Step::Apply(caller, Application::Call(Callee::Constructor(target), _), Arguments::End(), _, _, _), ..], image,
    } => { k: [Step::SignalTrap(caller, "unlinked-constructor"), ..] };
    enter_constructor: {
        k: [Invoke::Constructor(caller, LinkedEntry::Member(resource, _, _, _, body), target, values, destination, activation), ..],
        image, next_identity: id, instances, instance_events,
    } => {
        k: [Execute(Utxo(id), body, Activation(values, map::empty())),
            Step::CollectResource(caller, id, resource, destination, activation), ..],
        instances: map::update(instances, id, FreshResource(resource, LookupDeclaration(image, resource))),
        next_identity: id + 1,
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Create(caller, id, target, values)), list::item(Event::Enter(Utxo(id), target, values)))),
    };
    finish_constructor: {
        k: [Step::CollectResource(caller, id, resource, destination, activation), ..], instance_events,
    } => {
        k: [Evaluate(caller, Value(ValueData::Handle(id, resource)), destination, activation), ..],
        instance_events: list::concat(instance_events, list::item(Event::Receive(caller, Utxo(id),
            AggregateType::Resource(resource), ValueData::Handle(id, resource)))),
    };

    probe_resource_abi: {
        k: [Step::Apply(caller, Application::HasAbi(methods), Arguments::End(),
            [ValueData::Handle(id, resource)], destination, activation), ..], instances,
    } => {
        k: [Evaluate(caller, Value(AdvertisesAbi(instances, id, resource, methods)), destination, activation), ..],
    };
    resolve_abi_method: {
        k: [Step::Apply(caller, Application::Call(Callee::AbiMethod(name), result), Arguments::End(),
            [ValueData::Handle(id, resource), arguments @ ..], destination, activation), ..],
    } => {
        k: [Step::Apply(caller, Application::Call(Callee::Method(AbiMethodTarget(resource, name)), result),
            Arguments::End(), [ValueData::Handle(id, resource), ..arguments], destination, activation), ..],
    };

    #[k::requires(DeclaredMethod(image, target, values))]
    resolve_resource_method: {
        k: [Step::Apply(caller, Application::Call(Callee::Method(target), _), Arguments::End(),
            values, destination, activation), ..], image,
    } => {
        k: [Invoke::Method(caller, LookupDeclaration(image, target), target, list::get(values, 0),
            list::range(values, 1, 0), destination, activation), ..],
    };
    #[k::requires(!DeclaredMethod(image, target, values))]
    missing_resource_method: {
        k: [Step::Apply(caller, Application::Call(Callee::Method(target), _), Arguments::End(), values, _, _), ..], image,
    } => { k: [Step::SignalTrap(caller, "unlinked-resource-method"), ..] };
    #[k::requires(AvailableResourceMethod(LinkedEntry::Member(owner, name, parameters, result, body), resource, instances, id))]
    enter_resource_method: {
        k: [Invoke::Method(caller, LinkedEntry::Member(owner, name, parameters, result, body), target, ValueData::Handle(id, resource),
            values, destination, activation), ..], instances, instance_events,
    } => {
        k: [Execute(Utxo(id), body, Activation(values, map::empty())),
            Step::ContinueExternal(caller, Utxo(id), destination, activation), ..],
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Call(caller, Utxo(id), target, values)), list::item(Event::Enter(Utxo(id), target, values)))),
    };
    #[k::requires(!AvailableResourceMethod(member, resource, instances, id))]
    unavailable_resource_method: {
        k: [Invoke::Method(caller, member, _, ValueData::Handle(id, resource), _, _, _), ..], instances,
    } => { k: [Step::SignalTrap(caller, "unavailable-resource-method"), ..] };
    finish_resume: {
        k: [Invoke::FinishResume(id), ..],
    } => { k: [Step::Returned(Utxo(id), AggregateType::Unit(), ValueData::Unit()), ..] };
    unwind_failed_resume: {
        k: [Step::Trapped(), Invoke::FinishResume(_), ..],
    } => { k: [Step::Trapped(), ..] };
}
