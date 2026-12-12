//! Call dispatch and returns across the guest's declared exports.

use super::observation::{Emission, Event};
use super::{Environment, Step, Target};
use crate::guest::Guest;
use crate::image::{
    Application, Arguments, EvaluatedValue, Function, HasDeclaration, LinkedCallable, ValueData,
};
use k::builtin::{list, map};
use starstream_typed_ast::call::Callee;

k::rules! {
    for Guest;
    use Environment::Activation;
    use EvaluatedValue::Value;
    use Step::{Apply, ContinueCall, ContinueExternal, Evaluate, Execute, Returned, SignalTrap};

    enter_legacy_function: {
        k: [Apply(receiver, Application::Call(Callee::Script(name), _), Arguments::End(),
            values, destination, activation), ..], image,
    } => {
        k: [Execute(receiver, Function(image, name), Activation(values, map::empty())),
            ContinueCall(receiver, destination, activation), ..],
    };
    #[k::requires(HasDeclaration(image, target))]
    enter_local_helper: {
        k: [Apply(receiver, Application::Call(Callee::Local(target), _), Arguments::End(),
            values, destination, activation), ..], image,
    } => {
        k: [Execute(receiver, LinkedCallable(image, target), Activation(values, map::empty())),
            ContinueCall(receiver, destination, activation), ..],
    };
    #[k::requires(HasDeclaration(image, target))]
    enter_imported_coordinator: {
        k: [Apply(receiver, Application::Call(Callee::Coordinator(target), _), Arguments::End(),
            values, destination, activation), ..], image, next_call_instance: id, instance_events,
    } => {
        k: [Execute(Target::Coordinator(id, target), LinkedCallable(image, target), Activation(values, map::empty())),
            ContinueExternal(receiver, Target::Coordinator(id, target), destination, activation), ..],
        next_call_instance: id + 1,
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Call(receiver, Target::Coordinator(id, target), target, values)),
            list::item(Event::Enter(Target::Coordinator(id, target), target, values)))),
    };
    return_external_call: {
        k: [Returned(callee, ty, value), ContinueExternal(caller, callee, destination, activation), ..], instance_events,
    } => {
        k: [Evaluate(caller, Value(value), destination, activation), ..],
        instance_events: list::concat(instance_events, list::concat(
            list::item(Event::Return(callee, ty, value)), list::item(Event::Receive(caller, callee, ty, value)))),
    };
    #[k::requires(!HasDeclaration(image, target))]
    missing_local_helper: {
        k: [Apply(receiver, Application::Call(Callee::Local(target), _), Arguments::End(), _, _, _), ..], image,
    } => { k: [SignalTrap(receiver, "unlinked-helper"), ..] };
    #[k::requires(!HasDeclaration(image, target))]
    missing_imported_coordinator: {
        k: [Apply(receiver, Application::Call(Callee::Coordinator(target), _), Arguments::End(), _, _, _), ..], image,
    } => { k: [SignalTrap(receiver, "unlinked-coordinator"), ..] };
    emit_application_event: {
        k: [Apply(receiver, Application::Emit(event), Arguments::End(), values, destination, activation), ..], application_events,
    } => {
        k: [Evaluate(receiver, Value(ValueData::Unit()), destination, activation), ..],
        application_events: list::concat(application_events, list::item(Emission::Emit(receiver, event, values))),
    };
}
