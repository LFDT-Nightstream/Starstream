//! Shared instruction evaluation for scripts, functions, and resource entry points.

pub mod expression;
pub mod utxo;

use self::{
    expression::ValueOf,
    utxo::{StorageOf, Suspension},
};
use crate::guest::Guest;
use crate::image::{
    AggregateType, Arguments, Code, EvaluatedValue, Evaluation, Function, Instruction, Operands,
    RuntimeValue, ValueData, ValueType,
};
use k::builtin::{Int, List, Map, list, map, string};
use starstream_typed_ast::host::HostFunction;

k::sorts! {
    Activation;
    Receiver;
    Destination;
    Execution: k::KItem;
}

#[k::constructors(sort = Activation, result = k::KResult, internal)]
pub enum Environment {
    #[k::syntax("#activation({arguments}, {locals})")]
    Activation {
        arguments: List<RuntimeValue>,
        locals: Map<Int, RuntimeValue>,
    },
}

#[k::constructors(sort = Receiver, result = k::KResult, internal)]
pub enum Target {
    #[k::syntax("#script({name})")]
    Script { name: string::String },
    #[k::syntax("#utxo({id})")]
    Utxo { id: Int },
}

#[k::constructors(sort = Destination, result = k::KResult, internal)]
pub enum DestinationKind {
    #[k::syntax("#discardThen({next})")]
    Ignore { next: Code },
    #[k::syntax("#writeTo({field}, {next})")]
    Write { field: string::String, next: Code },
    #[k::syntax("#assignTo({slot}, {next})")]
    Assign { slot: Int, next: Code },
    #[k::syntax("#selectBranch({yes}, {no})")]
    Select { yes: Code, no: Code },
    #[k::syntax("#returnToCaller({ty})")]
    ReturnToCaller { ty: ValueType },
    #[k::syntax("#appendHostArgument({function}, {rest}, {values}, {result}, {slot}, {next})")]
    AppendHostArgument {
        function: HostFunction,
        rest: Operands,
        values: List<RuntimeValue>,
        result: ValueType,
        slot: Int,
        next: Code,
    },
    #[k::syntax("#appendArgument({name}, {rest}, {values}, {slot}, {next})")]
    AppendArgument {
        name: string::String,
        rest: Operands,
        values: List<RuntimeValue>,
        slot: Int,
        next: Code,
    },
}

#[k::constructors(sort = Execution, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#execute({receiver}, {body}, {activation})")]
    Execute {
        receiver: Receiver,
        body: Code,
        activation: Activation,
    },
    #[k::syntax("#evaluate({receiver}, {value}, {target}, {activation})")]
    Evaluate {
        receiver: Receiver,
        value: Evaluation,
        target: Destination,
        activation: Activation,
    },
    #[k::syntax(
        "#prepareCall({receiver}, {name}, {operands}, {values}, {slot}, {next}, {activation})"
    )]
    PrepareCall {
        receiver: Receiver,
        name: string::String,
        operands: Operands,
        values: List<RuntimeValue>,
        slot: Int,
        next: Code,
        activation: Activation,
    },
    #[k::syntax("#continueCall({slot}, {next}, {activation})")]
    ContinueCall {
        slot: Int,
        next: Code,
        activation: Activation,
    },
    #[k::syntax("#resumeFrom({id}, {suspension})")]
    ResumeFrom { id: Int, suspension: Suspension },
    #[k::syntax("#returned({receiver}, {ty}, {value})")]
    Returned {
        receiver: Receiver,
        ty: ValueType,
        value: RuntimeValue,
    },
    #[k::syntax("#trapped")]
    Trapped(),
}

k::rules! {
    for Guest;
    use DestinationKind::*;
    use Environment::Activation;
    use EvaluatedValue::{Value, Trap};
    use Instruction::*;
    use Step::*;

    evaluate_discarded_value: {
        k: [Execute(receiver, Discard(operand, next), Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            Ignore(next), Activation(arguments, locals)), ..],
    };
    discard_value: {
        k: [Evaluate(receiver, Value(_), Ignore(next), activation), ..],
    } => { k: [Execute(receiver, next, activation), ..] };
    evaluate_local_value: {
        k: [Execute(receiver, SetLocal(slot, operand, next), Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            Assign(slot, next), Activation(arguments, locals)), ..],
    };
    assign_local: {
        k: [Evaluate(receiver, Value(value), Assign(slot, next), Activation(arguments, locals)), ..],
    } => {
        k: [Execute(receiver, next, Activation(arguments, map::update(locals, slot, value))), ..],
    };
    evaluate_condition: {
        k: [Execute(receiver, Branch(operand, yes, no), Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            Select(yes, no), Activation(arguments, locals)), ..],
    };
    branch_true: {
        k: [Evaluate(receiver, Value(true), Select(yes, _), activation), ..],
    } => { k: [Execute(receiver, yes, activation), ..] };
    branch_false: {
        k: [Evaluate(receiver, Value(false), Select(_, no), activation), ..],
    } => { k: [Execute(receiver, no, activation), ..] };

    prepare_function_call: {
        k: [Execute(receiver, Call(name, operands, slot, next), activation), ..],
    } => { k: [PrepareCall(receiver, name, operands, list::empty(), slot, next, activation), ..] };
    evaluate_call_argument: {
        k: [PrepareCall(receiver, name, Arguments::Next(operand, rest), values, slot, next,
            Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            AppendArgument(name, rest, values, slot, next), Activation(arguments, locals)), ..],
    };
    append_call_argument: {
        k: [Evaluate(receiver, Value(value), AppendArgument(name, rest, values, slot, next), activation), ..],
    } => {
        k: [PrepareCall(receiver, name, rest, list::concat(values, list::item(value)), slot, next, activation), ..],
    };
    enter_function_call: {
        k: [PrepareCall(receiver, name, Arguments::End(), values, slot, next, activation), ..], image,
    } => {
        k: [Execute(receiver, Function(image, name), Activation(values, map::empty())),
            ContinueCall(slot, next, activation), ..],
    };
    return_to_function_caller: {
        k: [Returned(receiver, _, value), ContinueCall(slot, next, Activation(arguments, locals)), ..],
    } => { k: [Execute(receiver, next, Activation(arguments, map::update(locals, slot, value))), ..] };

    evaluate_return_value: {
        k: [Execute(receiver, Return(ty, operand), Activation(arguments, locals)), ..], checked, instances,
    } => {
        k: [Evaluate(receiver, ValueOf(operand, StorageOf(receiver, instances), arguments, locals, checked),
            ReturnToCaller(ty), Activation(arguments, locals)), ..],
    };
    return_value: {
        k: [Evaluate(receiver, Value(value), ReturnToCaller(ty), _), ..],
    } => { k: [Returned(receiver, ty, value), ..] };
    return_unit: {
        k: [Execute(receiver, ReturnUnit(), _), ..],
    } => { k: [Returned(receiver, AggregateType::Unit(), ValueData::Unit()), ..] };
    trap_during_evaluation: {
        k: [Evaluate(_, Trap(), _, _), ..],
    } => { k: [Trapped(), ..] };
    unwind_failed_call: {
        k: [Trapped(), ContinueCall(_, _, _), ..],
    } => { k: [Trapped(), ..] };
}
