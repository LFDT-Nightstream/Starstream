//! UTXO storage and the yield, resume, and retirement transitions.

use super::expression::ValueOf;
use super::{Activation, DestinationKind, Environment, Receiver, Step, Target};
use crate::guest::Guest;
use crate::image::{Capabilities, Code, EvaluatedValue, Instruction};
use k::builtin::{Int, Map, map, string};

k::sorts! {
    Instance;
    Status;
    Suspension;
}

#[k::constructors(sort = Instance, result = k::KResult, internal)]
pub enum Resource {
    #[k::syntax("#instance({resource}, {storage}, {status})")]
    Instance {
        resource: string::String,
        storage: Map<string::String, Int>,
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

#[k::function(partial, internal)]
pub fn StorageOf(
    receiver: k::Term<Receiver>,
    instances: k::Term<Map<Int, Instance>>,
) -> k::Term<Map<string::String, Int>>;

#[k::function(total, internal)]
pub fn InstanceStorage(instance: k::Term<Instance>) -> k::Term<Map<string::String, Int>>;

#[k::function(total, internal)]
pub fn WriteField(
    instance: k::Term<Instance>,
    field: k::Term<string::String>,
    value: k::Term<Int>,
) -> k::Term<Instance>;

#[k::function(total, internal)]
pub fn SetStatus(instance: k::Term<Instance>, status: k::Term<Status>) -> k::Term<Instance>;

#[k::function(partial, internal)]
pub fn SuspendedFrame(instance: k::Term<Instance>) -> k::Term<Suspension>;

k::equations! {
    for StorageOf;
    script_storage: (Target::Script(_), _) => map::empty();
    resource_storage: (Target::Utxo(id), instances) => InstanceStorage(map::get(instances, id));
}

k::equations! {
    for InstanceStorage;
    instance_fields: (Resource::Instance(_, storage, _)) => storage;
}

k::equations! {
    for WriteField;
    write_field: (Resource::Instance(resource, storage, status), field, value) =>
        Resource::Instance(resource, map::update(storage, field, value), status);
}

k::equations! {
    for SetStatus;
    update_status: (Resource::Instance(resource, storage, _), status) =>
        Resource::Instance(resource, storage, status);
}

k::equations! {
    for SuspendedFrame;
    saved_frame: (Resource::Instance(_, _, Lifecycle::Suspended(frame))) => frame;
}

k::rules! {
    for Guest;
    use DestinationKind::Write;
    use Environment::Activation;
    use EvaluatedValue::Value;
    use Frame::Continuation;
    use Instruction::{Resume, Retire, Store, Suspend};
    use Lifecycle::{Retired, Running, Suspended};
    use Step::{Evaluate, Execute, ResumeFrom};
    use Target::Utxo;

    evaluate_storage_value: {
        k: [Execute(receiver, Store(field, operand, next), Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            Write(field, next), Activation(arguments, locals)), ..],
    };
    write_instance_storage: {
        k: [Evaluate(Utxo(id), Value(value), Write(field, next), activation), ..], instances,
    } => {
        k: [Execute(Utxo(id), next, activation), ..],
        instances: map::update(instances, id, WriteField(map::get(instances, id), field, value)),
    } where value: Int;

    suspend_instance: {
        k: [Execute(Utxo(id), Suspend(point, methods, next), activation), ..], instances,
    } => {
        k: [..], instances: map::update(instances, id,
            SetStatus(map::get(instances, id), Suspended(Continuation(point, methods, next, activation)))),
    };
    resume_instance: {
        k: [Execute(Utxo(id), Resume(), _), ..], instances,
    } => {
        k: [ResumeFrom(id, SuspendedFrame(map::get(instances, id))), ..],
        instances: map::update(instances, id, SetStatus(map::get(instances, id), Running())),
    };
    restore_activation: {
        k: [ResumeFrom(id, Continuation(_, _, next, saved)), ..],
    } => { k: [Execute(Utxo(id), next, saved), ..] };
    retire_instance: {
        k: [Execute(Utxo(id), Retire(), _), ..], instances,
    } => {
        k: [..], instances: map::update(instances, id, SetStatus(map::get(instances, id), Retired())),
    };
}
