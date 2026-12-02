//! The guest's request/reply interface. Embedding configurations supply replies.

use crate::guest::Guest;
use crate::image::{
    AggregateType, Arguments, Code, EvaluatedValue, Instruction, Members, Operands, RuntimeValue,
    ValueData, ValueType, ValueTypes,
};
use crate::runtime::expression::ValueOf;
use crate::runtime::utxo::StorageOf;
use crate::runtime::{Activation, DestinationKind, Environment, Receiver, Step};
use k::builtin::{Bool, Int, List, list, map, string};
use starstream_syntax::{IntegerType, Type};
use starstream_typed_ast::host::HostFunction;
use starstream_typed_ast::integer_bounds::{Minimum, Modulus};

k::sorts! {
    HostRequest;
    HostReply;
    HostStatus;
    HostStep: k::KItem;
}

#[k::constructors(sort = HostRequest, result = k::KResult, internal)]
pub enum Request {
    #[k::syntax("#hostRequest({id}, {function}, {arguments}, {result})")]
    Call {
        id: Int,
        function: HostFunction,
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
    Answered { request: HostRequest, reply: HostReply },
}

#[k::constructors(sort = HostStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#hostArguments({receiver}, {function}, {operands}, {values}, {result}, {slot}, {next}, {activation})")]
    Arguments {
        receiver: Receiver,
        function: HostFunction,
        operands: Operands,
        values: List<RuntimeValue>,
        result: ValueType,
        slot: Int,
        next: Code,
        activation: Activation,
    },
    #[k::syntax("#awaitHost({receiver}, {slot}, {next}, {activation})")]
    Await { receiver: Receiver, slot: Int, next: Code, activation: Activation },
}

k::rules! {
    for Guest;
    use Environment::Activation;

    start_host_call: {
        k: [Step::Execute(receiver, Instruction::HostCall(function, operands, result, slot, next), activation), ..],
    } => {
        k: [Control::Arguments(receiver, function, operands, list::empty(), result, slot, next, activation), ..],
    };
    evaluate_host_argument: {
        k: [Control::Arguments(receiver, function, Arguments::Next(operand, rest), values,
            result, slot, next, Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Step::Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            DestinationKind::AppendHostArgument(function, rest, values, result, slot, next),
            Activation(arguments, locals)), ..],
    };
    append_host_argument: {
        k: [Step::Evaluate(receiver, EvaluatedValue::Value(value),
            DestinationKind::AppendHostArgument(function, rest, values, result, slot, next), activation), ..],
    } => {
        k: [Control::Arguments(receiver, function, rest, list::concat(values, list::item(value)),
            result, slot, next, activation), ..],
    };
    request_host: {
        k: [Control::Arguments(receiver, function, Arguments::End(), values, result, slot, next, activation), ..],
        host_status: Status::Idle(), next_request_id: id,
    } => {
        k: [Control::Await(receiver, slot, next, activation), ..],
        host_status: Status::Waiting(Request::Call(id, function, values, result)),
        next_request_id: id + 1,
    };
    #[k::requires(id == reply_id && AcceptsHostValue(ty, value))]
    resume_guest: {
        k: [Control::Await(receiver, slot, next, Activation(arguments, locals)), ..],
        host_status: Status::Answered(Request::Call(id, _, _, ty), Reply::Result(reply_id, value)),
    } => {
        k: [Step::Execute(receiver, next, Activation(arguments, map::update(locals, slot, value))), ..],
        host_status: Status::Idle(),
    };
    #[k::requires(id == reply_id && !AcceptsHostValue(ty, value))]
    invalid_host_value: {
        k: [Control::Await(_, _, _, _), ..],
        host_status: Status::Answered(Request::Call(id, _, _, ty), Reply::Result(reply_id, value)),
    } => { k: [Step::Trapped(), ..], host_status: Status::Idle() };
    #[k::requires(id == reply_id)]
    host_failed: {
        k: [Control::Await(_, _, _, _), ..],
        host_status: Status::Answered(Request::Call(id, _, _, _), Reply::Failed(reply_id, _)),
    } => { k: [Step::Trapped(), ..], host_status: Status::Idle() };
}

#[k::function(total, internal)]
pub fn ReplyId(reply: k::Term<HostReply>) -> k::Term<Int>;

k::equations! {
    for ReplyId;
    return_id: (Reply::Result(id, _)) => id;
    failure_id: (Reply::Failed(id, _)) => id;
}

#[k::function(total, internal)]
pub fn AcceptsHostValue(ty: k::Term<ValueType>, value: k::Term<RuntimeValue>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn AcceptsTuple(
    members: k::Term<ValueTypes>, values: k::Term<List<RuntimeValue>>, index: k::Term<Int>,
) -> k::Term<Bool>;

#[k::equation]
fn integer_reply_in_range(
    width: IntegerType, value: Int,
    k::term![AcceptsHostValue(width, value)]: k::Term<Bool>,
) -> k::Term<Bool> {
    value >= Minimum(width) && value < Minimum(width) + Modulus(width)
}

k::equations! {
    for AcceptsHostValue;
    accept_unit: (AggregateType::Unit(), ValueData::Unit()) => true;
    accept_boolean_true: (Type::Bool(), true) => true;
    accept_boolean_false: (Type::Bool(), false) => true;
    accept_tuple: (AggregateType::Tuple(members), ValueData::Tuple(values)) => AcceptsTuple(members, values, 0);
    #[k::equation(owise)]
    wrong_value_type: (_, _) => false;
}

k::equations! {
    for AcceptsTuple;
    #[k::requires(index < list::size(values))]
    next_member: (Members::More(ty, rest), values, index) =>
        AcceptsHostValue(ty, list::get(values, index)) && AcceptsTuple(rest, values, index + 1);
    #[k::requires(index == list::size(values))]
    missing_member: (Members::More(_, _), values, index) => false;
    no_more_members: (Members::End(), values, index) => index == list::size(values);
}
