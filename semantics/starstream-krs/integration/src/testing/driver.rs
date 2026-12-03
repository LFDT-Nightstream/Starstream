//! Driver actions, resource state, and observations of the typed machine.

use crate::Machine;
use crate::image::{
    AggregateType, Constructor, HasMethod, InitialStorage, Integer, Members, Method,
    RuntimeValue, Script, ValueData,
};
use crate::runtime::utxo::{Frame, Instance, Lifecycle, Resource, Suspension};
use crate::runtime::{Environment, Step, Target};
use k::builtin::{Bool, Int, List, Map, list, map, string};
use starstream_interpret::host::{self, ReplyId};
use starstream_interpret::reading::{BoolReading, HostCallReading, ReadingField, ScriptReading, ValueReading};

k::sorts! {
    Action: k::KItem;
    Saved;
    DriverControl: k::KItem;
}

#[k::constructors(sort = Action, result = k::KResult)]
pub enum Command {
    #[k::syntax("callScript({name}, {arguments})")]
    CallScript {
        name: string::String,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("construct({handle}, {resource}, {constructor}, {arguments})")]
    Construct {
        handle: string::String,
        resource: string::String,
        constructor: string::String,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("call({handle}, {method}, {arguments})")]
    Call {
        handle: string::String,
        method: string::String,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("inspect({handle}, {field})")]
    Inspect {
        handle: string::String,
        field: string::String,
    },
    #[k::syntax("inspectLifecycle({handle})")]
    InspectLifecycle { handle: string::String },
    #[k::syntax("checkMethod({handle}, {method})")]
    CheckMethod {
        handle: string::String,
        method: string::String,
    },
    #[k::syntax("save({handle}, {snapshot})")]
    Save {
        handle: string::String,
        snapshot: string::String,
    },
    #[k::syntax("reload({snapshot}, {handle})")]
    Reload {
        snapshot: string::String,
        handle: string::String,
    },
    #[k::syntax("release({handle})")]
    Release { handle: string::String },
}

#[k::constructors(sort = Saved, result = k::KResult, internal)]
pub enum Persisted {
    #[k::syntax("#saved({resource}, {storage}, {frame})")]
    Snapshot {
        resource: string::String,
        storage: Map<string::String, Int>,
        frame: Suspension,
    },
}

#[k::constructors(sort = DriverControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#dispatch")]
    Dispatch(),
    #[k::syntax("#invoke({id}, {instance}, {method}, {arguments})")]
    Invoke {
        id: Int,
        instance: Instance,
        method: string::String,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#restore({id}, {snapshot})")]
    Restore { id: Int, snapshot: Saved },
}

k::rules! {
    for Machine;
    use Command::*;
    use Control::*;
    use Lifecycle::{Running, Suspended};
    use Frame::Continuation;
    use Step::{Execute, Returned, Trapped};
    use Environment::Activation;
    use Target::Utxo;
    use Persisted::Snapshot;
    use Resource::Instance;

    dispatch_action: {
        k: [Dispatch()], pending: [action, rest @ ..],
    } => {
        k: [action], pending: rest,
    };
    finish_actions: {
        k: [Dispatch()], pending: [], outcome: _,
    } => { k: [], outcome: "completed" };
    finish_trap: {
        k: [Trapped(), Dispatch()], outcome: _,
    } => { k: [], outcome: "trap" };

    #[k::requires(id == ReplyId(reply))]
    answer_host_request: {
        k: [host::Control::Await(_, _, _, _), ..],
        host_status: host::Status::Waiting(host::Request::Call(id, function, arguments, result)),
        host_replies: [reply, rest @ ..], observations,
    } => {
        host_status: host::Status::Answered(host::Request::Call(id, function, arguments, result), reply),
        host_replies: rest,
        observations: list::concat(observations, list::item(HostCallReading(function))),
    };

    call_exported_script: {
        k: [CallScript(name, arguments)], image,
    } => {
        k: [Execute(Target::Script(name), Script(image, name), Activation(arguments, map::empty())), Dispatch()],
    };

    #[k::requires(!map::in_keys(handle, handles))]
    construct_utxo: {
        k: [Construct(handle, resource, constructor, arguments)], image,
        next_identity: id, handles, instances,
    } => {
        k: [Execute(Utxo(id), Constructor(image, resource, constructor),
            Activation(arguments, map::empty())), Dispatch()],
        instances: map::update(instances, id, Instance(resource, InitialStorage(image, resource), Running())),
        next_identity: id + 1,
        handles: map::update(handles, handle, id),
    };
    resolve_utxo_method: {
        k: [Call(handle, method, arguments)], handles: { handle -> id, .. }, instances,
    } => { k: [Invoke(id, map::get(instances, id), method, arguments)] };
    #[k::requires(HasMethod(methods, method))]
    invoke_utxo_method: {
        k: [Invoke(id, Instance(resource, _, Suspended(Continuation(_, methods, _, _))),
            method, arguments)],
        image,
    } => {
        k: [Execute(Utxo(id),
            Method(image, resource, method), Activation(arguments, map::empty())), Dispatch()],
    };
    observe_method_result: {
        k: [Returned(Utxo(id), Integer::I64(), value), Dispatch()], observations,
    } => {
        k: [Dispatch()],
        observations: list::concat(observations, list::item(ResultReading(id, value))),
    } where value: Int;
    finish_unit_method: {
        k: [Returned(Utxo(_), AggregateType::Unit(), ValueData::Unit()), Dispatch()],
    } => { k: [Dispatch()] };
    observe_script_result: {
        k: [Returned(Target::Script(name), ty, value), Dispatch()], observations,
    } => {
        k: [Dispatch()],
        observations: list::concat(observations, list::item(ScriptReading(name, ValueReading(ty, value)))),
    };
    #[k::requires(!map::in_keys(snapshot, snapshots))]
    save_suspended_utxo: {
        k: [Save(handle, snapshot)], handles: { handle -> id, .. }, snapshots, instances,
    } => {
        k: [Dispatch()],
        snapshots: map::update(snapshots, snapshot, SaveInstance(map::get(instances, id))),
    };
    #[k::requires(!map::in_keys(handle, handles))]
    resolve_snapshot: {
        k: [Reload(snapshot, handle)], handles, snapshots: { snapshot -> saved, .. }, next_identity: id,
    } => {
        k: [Restore(id, saved)],
        handles: map::update(handles, handle, id), next_identity: id + 1,
    };
    restore_suspended_utxo: {
        k: [Restore(id, Snapshot(resource, storage, frame))], instances,
    } => {
        k: [Dispatch()], instances: map::update(instances, id, Instance(resource, storage, Suspended(frame))),
    };
    release_driver_handle: {
        k: [Release(handle)], handles: { handle -> id, remaining @ .. }, instances,
    } => {
        k: [Dispatch()], handles: remaining, instances: map::remove(instances, id),
    };

    inspect_instance: {
        k: [Inspect(handle, field)], handles: { handle -> id, .. }, instances, observations,
    } => {
        k: [Dispatch()],
        observations: list::concat(observations, list::item(
            StateReading(handle, id, map::get(instances, id), field))),
    };
    inspect_lifecycle: {
        k: [InspectLifecycle(handle)], handles: { handle -> id, .. }, instances, observations,
    } => {
        k: [Dispatch()],
        observations: list::concat(observations, list::item(
            LifecycleReading(handle, id, map::get(instances, id)))),
    };
    inspect_capability: {
        k: [CheckMethod(handle, method)], handles: { handle -> id, .. }, instances, observations,
    } => {
        k: [Dispatch()],
        observations: list::concat(observations, list::item(
            MethodReading(handle, method, Available(map::get(instances, id), method)))),
    };
}

#[k::function(partial, internal)]
pub fn SaveInstance(instance: k::Term<Instance>) -> k::Term<Saved>;

k::equations! {
    for SaveInstance;
    save_suspended: (Resource::Instance(resource, storage, Lifecycle::Suspended(frame))) =>
        Persisted::Snapshot(resource, storage, frame);
}

#[k::function(total, internal)]
pub fn Available(instance: k::Term<Instance>, method: k::Term<string::String>) -> k::Term<Bool>;

k::equations! {
    for Available;
    use Lifecycle::*;
    suspended_available: (Resource::Instance(_, _, Suspended(Frame::Continuation(_, methods, _, _))), method) => HasMethod(methods, method);
    running_unavailable: (Resource::Instance(_, _, Running()), _) => false;
    retired_unavailable: (Resource::Instance(_, _, Retired()), _) => false;
}

#[k::function(partial, internal)]
pub fn StateReading(
    handle: k::Term<string::String>,
    id: k::Term<Int>,
    instance: k::Term<Instance>,
    field: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for StateReading;
    use Lifecycle::*;
    suspended_reading: (handle, id, Resource::Instance(_, storage, Suspended(Frame::Continuation(point, _, _, _))), field) =>
        SlotReading(handle, id, "suspended", point, field, map::get(storage, field));
    retired_reading: (handle, id, Resource::Instance(_, storage, Retired()), field) =>
        SlotReading(handle, id, "retired", 0, field, map::get(storage, field));
}

#[k::function(partial, internal)]
pub fn LifecycleReading(
    handle: k::Term<string::String>,
    id: k::Term<Int>,
    instance: k::Term<Instance>,
) -> k::Term<string::String>;

k::equations! {
    for LifecycleReading;
    at_yield: (handle, id, Resource::Instance(_, _, Lifecycle::Suspended(Frame::Continuation(point, _, _, _)))) =>
        LifePointReading("lifecycle", handle, id, "suspended", point);
    at_retirement: (handle, id, Resource::Instance(_, _, Lifecycle::Retired())) =>
        LifePointReading("lifecycle", handle, id, "retired", 0);
}

#[k::function(total, internal)]
pub fn LifePointReading(
    kind: k::Term<string::String>,
    handle: k::Term<string::String>,
    id: k::Term<Int>,
    life: k::Term<string::String>,
    point: k::Term<Int>,
) -> k::Term<string::String> {
    ReadingField(
        kind,
        ReadingField(
            handle,
            ReadingField(
                string::from_int(id),
                ReadingField(life, string::from_int(point)),
            ),
        ),
    )
}

#[k::function(total, internal)]
pub fn SlotReading(
    handle: k::Term<string::String>,
    id: k::Term<Int>,
    life: k::Term<string::String>,
    point: k::Term<Int>,
    field: k::Term<string::String>,
    value: k::Term<Int>,
) -> k::Term<string::String> {
    ReadingField(
        "state",
        ReadingField(
            handle,
            ReadingField(
                string::from_int(id),
                ReadingField(
                    life,
                    ReadingField(
                        string::from_int(point),
                        ReadingField(field, string::from_int(value)),
                    ),
                ),
            ),
        ),
    )
}

#[k::function(total, internal)]
pub fn MethodReading(
    handle: k::Term<string::String>,
    method: k::Term<string::String>,
    available: k::Term<Bool>,
) -> k::Term<string::String> {
    ReadingField(
        "method",
        ReadingField(handle, ReadingField(method, BoolReading(available))),
    )
}

#[k::function(total, internal)]
pub fn ResultReading(id: k::Term<Int>, value: k::Term<Int>) -> k::Term<string::String> {
    ReadingField(
        "result",
        ReadingField(string::from_int(id), string::from_int(value)),
    )
}
