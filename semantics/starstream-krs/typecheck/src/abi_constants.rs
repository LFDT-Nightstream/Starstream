//! Bind checked ABI events and effects and publish their typed definitions.

use crate::parameters::ParameterTypes;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::types::Expected;
use k::builtin::{List, Map, list, map, string};
use starstream_typed_ast::call::DeclId;
use starstream_typed_ast::effect::EffectFor;
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, TypedDefinition, TypedParameter};

k::sorts! { AbiConstant; }

#[k::constructors(sort = AbiConstant, result = k::KResult, internal)]
pub enum Constant {
    #[k::syntax("#eventDeclaration({abi}, {name}, {parameters})")]
    Event {
        abi: string::String,
        name: string::String,
        parameters: List<TypedParameter>,
    },
    #[k::syntax("#effectDeclaration({abi}, {name}, {parameters}, {result})")]
    Effect {
        abi: string::String,
        name: string::String,
        parameters: List<TypedParameter>,
        result: ValueType,
    },
}

#[k::function(partial, internal)]
pub fn AbiConstantBindings(
    declarations: k::Term<List<AbiConstant>>,
    module: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial)]
fn BindAbiConstant(
    declaration: k::Term<AbiConstant>,
    module: k::Term<string::String>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for AbiConstantBindings;
    next_binding: ([declaration, rest @ ..], module, bindings) =>
        AbiConstantBindings(rest, module, BindAbiConstant(declaration, module, bindings));
    done_binding: ([], _, bindings) => bindings;
}

k::equations! {
    for BindAbiConstant;
    bind_event: (Constant::Event(abi, name, parameters), module, bindings) =>
        map::update(bindings, Qualified::Event(name), BoundName::Bound(BindingPlace::Event(
            DeclId::AbiEvent(module, abi, name), ParameterTypes(parameters, 0)),
            Expected::Fixed(AggregateType::Unit()), false));
    bind_effect: (Constant::Effect(abi, name, parameters, result), module, bindings) =>
        map::update(bindings, name, BoundName::Bound(BindingPlace::Effect(EffectFor(module, abi, name),
            ParameterTypes(parameters, 0)), Expected::Fixed(result), false));
}

#[k::function(partial, internal)]
pub fn AbiConstantDefinitions(
    declarations: k::Term<List<AbiConstant>>,
    module: k::Term<string::String>,
) -> k::Term<List<TypedDefinition>> {
    CollectAbiDefinitions(declarations, module, [], [])
}

#[k::function(partial)]
fn CollectAbiDefinitions(
    declarations: k::Term<List<AbiConstant>>,
    module: k::Term<string::String>,
    events: k::Term<List<TypedDefinition>>,
    effects: k::Term<List<TypedDefinition>>,
) -> k::Term<List<TypedDefinition>>;

k::equations! {
    for CollectAbiDefinitions;
    event_artifact: ([Constant::Event(abi, name, parameters), rest @ ..], module, events, effects) =>
        CollectAbiDefinitions(rest, module, list::concat(events,
            list::item(Definition::Event(DeclId::AbiEvent(module, abi, name), parameters))), effects);
    effect_artifact: ([Constant::Effect(abi, name, parameters, result), rest @ ..], module, events, effects) =>
        CollectAbiDefinitions(rest, module, events,
            list::concat(effects, list::item(Definition::Effect(EffectFor(module, abi, name), parameters, result))));
    // Published definitions list events before effects, retaining source order within each kind.
    all_abi_definitions: ([], _, events, effects) => list::concat(events, effects);
}
