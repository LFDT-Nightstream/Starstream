//! The guest's request/reply interface. Embedding configurations supply replies.

use crate::guest::Guest;
use crate::image::{
    Application, Arguments, EvaluatedValue, Expression, Instruction, RuntimeValue, ValueType,
};
use crate::runtime::observation::Event;
use crate::runtime::{Activation, Destination, DestinationKind, Receiver, Step};
use crate::value::ValueMatchesType;
use k::builtin::{Int, List, list, string};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::host::HostFunction;

k::sorts! {
    HostTarget;
    impl HostTarget for HostFunction;
    HostRequest;
    HostReply;
    HostStatus;
    HostStep: k::KItem;
}

#[k::constructors(sort = HostTarget, result = k::KResult, internal)]
pub enum Target {
    #[k::syntax("componentExport({artifact}, {export})")]
    ComponentExport {
        artifact: string::String,
        export: string::String,
    },
}

#[k::constructors(sort = HostRequest, result = k::KResult, internal)]
pub enum Request {
    #[k::syntax("#hostRequest({id}, {function}, {arguments}, {result})")]
    Call {
        id: Int,
        function: HostTarget,
        arguments: List<RuntimeValue>,
        result: ValueType,
    },
}

#[k::constructors(sort = HostReply, result = k::KResult)]
pub enum Reply {
    #[k::syntax("hostResult({id}, {value})")]
    Result { id: Int, value: RuntimeValue },
    #[k::syntax("hostFailure({id}, {reason})")]
    Failed { id: Int, reason: string::String },
}

#[k::constructors(sort = HostStatus, result = k::KResult, internal)]
pub enum Status {
    #[k::syntax("#hostIdle")]
    Idle(),
    #[k::syntax("#hostWaiting({request})")]
    Waiting { request: HostRequest },
    #[k::syntax("#hostAnswered({request}, {reply})")]
    Answered {
        request: HostRequest,
        reply: HostReply,
    },
}

#[k::constructors(sort = HostStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax(
        "#requestHost({receiver}, {function}, {arguments}, {result}, {destination}, {activation})"
    )]
    Request {
        receiver: Receiver,
        function: HostTarget,
        arguments: List<RuntimeValue>,
        result: ValueType,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#awaitHost({receiver}, {request}, {destination}, {activation})")]
    Await {
        receiver: Receiver,
        request: Int,
        destination: Destination,
        activation: Activation,
    },
}

k::rules! {
    for Guest;

    start_host_call: {
        k: [Step::Execute(receiver, Instruction::HostCall(function, operands, result, slot, next), activation), ..],
    } => {
        k: [Step::Resolve(receiver, Expression::Apply(Application::Call(Callee::Host(function), result), operands),
            DestinationKind::Assign(slot, next), activation), ..],
    };
    resolve_wit_request: {
        k: [Step::Apply(receiver, Application::Call(Callee::Host(function), result), Arguments::End(), values, destination, activation), ..],
    } => {
        k: [Control::Request(receiver, function, values, result, destination, activation), ..],
    };
    resolve_component_request: {
        k: [Step::Apply(receiver, Application::Call(Callee::Wasm(artifact, export), result), Arguments::End(), values, destination, activation), ..],
    } => {
        k: [Control::Request(receiver, Target::ComponentExport(artifact, export), values, result, destination, activation), ..],
    };
    request_host: {
        k: [Control::Request(receiver, function, values, result, destination, activation), ..],
        host_status: Status::Idle(), next_request_id: id, instance_events,
    } => {
        k: [Control::Await(receiver, id, destination, activation), ..],
        host_status: Status::Waiting(Request::Call(id, function, values, result)),
        next_request_id: id + 1,
        instance_events: list::concat(instance_events,
            list::item(Event::HostRequested(receiver, Request::Call(id, function, values, result)))),
    };
    #[k::requires(id == reply_id && ValueMatchesType(ty, value))]
    resume_guest: {
        k: [Control::Await(receiver, id, destination, activation), ..],
        host_status: Status::Answered(Request::Call(id, _, _, ty), Reply::Result(reply_id, value)),
        instance_events,
    } => {
        k: [Step::Evaluate(receiver, EvaluatedValue::Value(value), destination, activation), ..],
        host_status: Status::Idle(),
        instance_events: list::concat(instance_events,
            list::item(Event::HostReplied(receiver, Reply::Result(reply_id, value)))),
    };
    #[k::requires(id == reply_id && !ValueMatchesType(ty, value))]
    invalid_host_value: {
        k: [Control::Await(receiver, id, _, _), ..],
        host_status: Status::Answered(Request::Call(id, _, _, ty), Reply::Result(reply_id, value)),
        instance_events,
    } => {
        k: [Step::SignalTrap(receiver, "invalid-host-result"), ..], host_status: Status::Idle(),
        instance_events: list::concat(instance_events,
            list::item(Event::HostReplied(receiver, Reply::Result(reply_id, value)))),
    };
    #[k::requires(id == reply_id)]
    host_failed: {
        k: [Control::Await(receiver, id, _, _), ..],
        host_status: Status::Answered(Request::Call(id, _, _, _), Reply::Failed(reply_id, reason)),
        instance_events,
    } => {
        k: [Step::SignalTrap(receiver, "host-failure"), ..], host_status: Status::Idle(),
        instance_events: list::concat(instance_events,
            list::item(Event::HostReplied(receiver, Reply::Failed(reply_id, reason)))),
    };
}

#[k::function(total, internal)]
pub fn ReplyId(reply: k::Term<HostReply>) -> k::Term<Int>;

k::equations! {
    for ReplyId;
    return_id: (Reply::Result(id, _)) => id;
    failure_id: (Reply::Failed(id, _)) => id;
}
