//! Shared instruction evaluation for scripts, functions, and resource entry points.

mod call;
pub mod effect;
pub mod expression;
pub mod invocation;
mod loops;
pub mod observation;
mod place;
pub mod snapshot;
pub mod token;
pub mod utxo;
mod variant;

use self::expression::BinaryOperation;
use self::observation::Event;
use self::utxo::Suspension;
use crate::guest::Guest;
use crate::image::{
    AggregateType, Application, Code, EvaluatedValue, Evaluation, Expression, Instruction, Operand,
    OperandApplication, Operands, RuntimeValue, ValueData, ValueType, VariantBranch,
};
use k::builtin::{Int, List, Map, list, map, string};
use starstream_typed_ast::call::{Callee, DeclarationId};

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
    #[k::syntax("#coordinator({id}, {declaration})")]
    Coordinator { id: Int, declaration: DeclarationId },
    #[k::syntax("#utxo({id})")]
    Utxo { id: Int },
    #[k::syntax("#token({id})")]
    Token { id: Int },
}

#[k::constructors(sort = Destination, result = k::KResult, internal)]
pub enum DestinationKind {
    #[k::syntax("#discardThen({next})")]
    Ignore { next: Code },
    #[k::syntax("#writeTo({field}, {next})")]
    Write { field: string::String, next: Code },
    #[k::syntax("#assignTo({slot}, {next})")]
    Assign { slot: Int, next: Code },
    #[k::syntax("#assignCapturedPlace({slot}, {next})")]
    AssignCapture { slot: Int, next: Code },
    #[k::syntax("#selectBranch({yes}, {no})")]
    Select { yes: Code, no: Code },
    #[k::syntax("#selectVariant({arms})")]
    SelectVariant { arms: List<VariantBranch> },
    #[k::syntax("#selectWhile({condition}, {body}, {next})")]
    SelectWhile {
        condition: Operand,
        body: Code,
        next: Code,
    },
    #[k::syntax("#selectPreparedWhile")]
    SelectPreparedWhile(),
    #[k::syntax("#returnToCaller({ty})")]
    ReturnToCaller { ty: ValueType },
    #[k::syntax("#appendOperand({operation}, {rest}, {values}, {destination})")]
    AppendOperand {
        operation: OperandApplication,
        rest: Operands,
        values: List<RuntimeValue>,
        destination: Destination,
    },
    #[k::syntax("#resolveRight({op}, {rhs}, {destination})")]
    ResolveRight {
        op: BinaryOperation,
        rhs: Operand,
        destination: Destination,
    },
    #[k::syntax("#evaluatePair({op}, {lhs}, {destination})")]
    EvaluatePair {
        op: BinaryOperation,
        lhs: RuntimeValue,
        destination: Destination,
    },
    #[k::syntax("#chooseResult({yes}, {no}, {destination})")]
    ChooseResult {
        yes: Operand,
        no: Operand,
        destination: Destination,
    },
    #[k::syntax("#extractElement({index}, {destination})")]
    ExtractElement {
        index: Int,
        destination: Destination,
    },
}

#[k::constructors(sort = Execution, result = k::KResult, internal)]
pub enum Step {
    #[k::syntax("#resolveOperand({receiver}, {operand}, {destination}, {activation})")]
    Resolve {
        receiver: Receiver,
        operand: Operand,
        destination: Destination,
        activation: Activation,
    },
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
        "#prepareApplication({receiver}, {operation}, {operands}, {values}, {destination}, {activation})"
    )]
    Apply {
        receiver: Receiver,
        operation: OperandApplication,
        operands: Operands,
        values: List<RuntimeValue>,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#continueCall({receiver}, {destination}, {activation})")]
    ContinueCall {
        receiver: Receiver,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#continueExternal({caller}, {callee}, {destination}, {activation})")]
    ContinueExternal {
        caller: Receiver,
        callee: Receiver,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#nextWhile({condition}, {body}, {next})")]
    NextWhile {
        condition: Operand,
        body: Code,
        next: Code,
    },
    #[k::syntax("#nextPreparedWhile({test}, {slot}, {body}, {next})")]
    NextPreparedWhile {
        test: Code,
        slot: Int,
        body: Code,
        next: Code,
    },
    #[k::syntax("#collectResource({caller}, {id}, {resource}, {destination}, {activation})")]
    CollectResource {
        caller: Receiver,
        id: Int,
        resource: DeclarationId,
        destination: Destination,
        activation: Activation,
    },
    #[k::syntax("#resumeFrom({id}, {suspension})")]
    ResumeFrom { id: Int, suspension: Suspension },
    #[k::syntax("#retiringConstructor({id})")]
    RetiringConstructor { id: Int },
    #[k::syntax("#returned({receiver}, {ty}, {value})")]
    Returned {
        receiver: Receiver,
        ty: ValueType,
        value: RuntimeValue,
    },
    #[k::syntax("#signalTrap({receiver}, {kind})")]
    SignalTrap {
        receiver: Receiver,
        kind: string::String,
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
        k: [Execute(receiver, Discard(operand, next), activation), ..],
    } => {
        k: [Resolve(receiver, operand, Ignore(next), activation), ..],
    };
    discard_value: {
        k: [Evaluate(receiver, Value(_), Ignore(next), activation), ..],
    } => { k: [Execute(receiver, next, activation), ..] };
    evaluate_local_value: {
        k: [Execute(receiver, SetLocal(slot, _, operand, next), activation), ..],
    } => {
        k: [Resolve(receiver, operand, Assign(slot, next), activation), ..],
    };
    #[k::requires(!place::IsPlaceReference(map::get_or_default(locals, slot, ValueData::Unit())))]
    assign_local: {
        k: [Evaluate(receiver, Value(value), Assign(slot, next), Activation(arguments, locals)), ..],
    } => {
        k: [Execute(receiver, next, Activation(arguments, map::update(locals, slot, value))), ..],
    };
    #[k::requires(place::IsPlaceReference(map::get_or_default(locals, slot, ValueData::Unit())))]
    assign_promoted_local: {
        k: [Evaluate(receiver, Value(value), Assign(slot, next), activation @ Activation(_, locals)), ..], live_places,
    } => {
        k: [Execute(receiver, next, activation), ..],
        live_places: place::StorePlace(map::get(locals, slot), value, live_places),
    };
    evaluate_capture_value: {
        k: [Execute(receiver, SetCapture(slot, operand, next), activation), ..],
    } => {
        k: [Resolve(receiver, operand, AssignCapture(slot, next), activation), ..],
    };
    assign_capture: {
        k: [Evaluate(receiver, Value(value), AssignCapture(slot, next), activation @ Activation(arguments, _)), ..],
        live_places,
    } => {
        k: [Execute(receiver, next, activation), ..],
        live_places: place::StorePlace(list::get(arguments, slot), value, live_places),
    };
    evaluate_condition: {
        k: [Execute(receiver, Branch(operand, yes, no), activation), ..],
    } => {
        k: [Resolve(receiver, operand, Select(yes, no), activation), ..],
    };
    branch_true: {
        k: [Evaluate(receiver, Value(true), Select(yes, _), activation), ..],
    } => { k: [Execute(receiver, yes, activation), ..] };
    branch_false: {
        k: [Evaluate(receiver, Value(false), Select(_, no), activation), ..],
    } => { k: [Execute(receiver, no, activation), ..] };

    prepare_function_call: {
        k: [Execute(receiver, Call(name, operands, slot, next), activation), ..],
    } => {
        k: [Resolve(receiver, Expression::Apply(Application::Call(Callee::Script(name), AggregateType::Unit()), operands),
            Assign(slot, next), activation), ..],
    };
    return_to_function_caller: {
        k: [Returned(_, _, value), ContinueCall(receiver, destination, activation), ..],
    } => { k: [Evaluate(receiver, Value(value), destination, activation), ..] };

    evaluate_return_value: {
        k: [Execute(receiver, Return(ty, operand), activation), ..],
    } => {
        k: [Resolve(receiver, operand, ReturnToCaller(ty), activation), ..],
    };
    return_value: {
        k: [Evaluate(receiver, Value(value), ReturnToCaller(ty), _), ..],
    } => { k: [Returned(receiver, ty, value), ..] };
    trap_during_evaluation: {
        k: [Evaluate(receiver, Trap(), _, _), ..],
    } => { k: [SignalTrap(receiver, "integer-trap"), ..] };
    record_trap: {
        k: [SignalTrap(receiver, kind), ..], instance_events,
    } => {
        k: [Trapped(), ..],
        instance_events: list::concat(instance_events, list::item(Event::Trap(receiver, kind))),
    };
    unwind_failed_call: {
        k: [Trapped(), ContinueCall(_, _, _), ..],
    } => { k: [Trapped(), ..] };
    unwind_failed_external_call: {
        k: [Trapped(), ContinueExternal(_, _, _, _), ..],
    } => { k: [Trapped(), ..] };
    unwind_failed_constructor: {
        k: [Trapped(), CollectResource(_, _, _, _, _), ..],
    } => { k: [Trapped(), ..] };
}
