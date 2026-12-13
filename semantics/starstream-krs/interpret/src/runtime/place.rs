//! Live mutable bindings shared between a lexical activation and its handlers.

use super::{Activation, Environment};
use crate::image::{CompiledHandler, HandlerCode, RuntimeValue, ValueData};
use k::builtin::{Bool, Int, List, Map, list, map};
use starstream_typed_ast::effect::{Capture, CaptureSource};

k::sorts! { Promotion; OwnedPlace; }

#[k::constructors(sort = OwnedPlace, result = k::KResult, internal)]
pub enum Binding {
    #[k::syntax("#ownedPlace({slot}, {place})")]
    Place { slot: Int, place: Int },
}

#[k::constructors(sort = Promotion, result = k::KResult, internal)]
pub enum Promoted {
    #[k::syntax("#promotedPlaces({activation}, {places}, {next}, {owned})")]
    Scope {
        activation: Activation,
        places: Map<Int, RuntimeValue>,
        next: Int,
        owned: List<OwnedPlace>,
    },
}

#[k::function(total, internal)]
pub fn IsPlaceReference(value: k::Term<RuntimeValue>) -> k::Term<Bool>;

k::equations! {
    for IsPlaceReference;
    reference: (ValueData::PlaceReference(_)) => true;
    #[k::equation(owise)]
    direct: (_) => false;
}

#[k::function(partial, internal)]
pub fn CurrentValue(
    value: k::Term<RuntimeValue>,
    places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<RuntimeValue>;

k::equations! {
    for CurrentValue;
    refer_to_live_place: (ValueData::PlaceReference(id), places) => map::get(places, id);
    #[k::equation(owise)]
    direct_value: (value, _) => value;
}

#[k::function(partial, internal)]
pub fn StorePlace(
    reference: k::Term<RuntimeValue>,
    value: k::Term<RuntimeValue>,
    places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>>;

k::equations! {
    for StorePlace;
    update_live_place: (ValueData::PlaceReference(id), value, places) => map::update(places, id, value);
}

#[k::function(partial, internal)]
pub fn PromoteHandlers(
    handlers: k::Term<List<HandlerCode>>,
    index: k::Term<Int>,
    state: k::Term<Promotion>,
) -> k::Term<Promotion>;

k::equations! {
    for PromoteHandlers;
    #[k::requires(index < list::size(handlers))]
    next_handler: (handlers, index, state) =>
        PromoteHandlers(handlers, index + 1, PromoteHandler(list::get(handlers, index), state));
    #[k::requires(index == list::size(handlers))]
    all_handlers_processed: (handlers, index, state) => state;
}

#[k::function(partial)]
fn PromoteHandler(handler: k::Term<HandlerCode>, state: k::Term<Promotion>) -> k::Term<Promotion>;

k::equations! {
    for PromoteHandler;
    no_captures: (CompiledHandler::Clause(_, _, _, _), state) => state;
    promote_captures: (CompiledHandler::CapturingClause(_, _, _, captures, _), state) =>
        PromoteCaptures(captures, state);
}

#[k::function(partial)]
fn PromoteCaptures(
    captures: k::Term<List<CaptureSource>>,
    state: k::Term<Promotion>,
) -> k::Term<Promotion>;

k::equations! {
    for PromoteCaptures;
    mutable_local: ([Capture::LocalPlace(slot, _), rest @ ..], state) =>
        PromoteCaptures(rest, PromoteLocal(slot, state));
    #[k::equation(owise)]
    other_capture: ([_, rest @ ..], state) => PromoteCaptures(rest, state);
    all_captures_processed: ([], state) => state;
}

#[k::function(partial)]
fn PromoteLocal(slot: k::Term<Int>, state: k::Term<Promotion>) -> k::Term<Promotion>;

k::equations! {
    for PromoteLocal;
    #[k::requires(IsPlaceReference(map::get(locals, slot)))]
    already_shared: (slot, state @ Promoted::Scope(Environment::Activation(_, locals), _, _, _)) => state;
    #[k::requires(!IsPlaceReference(map::get(locals, slot)))]
    allocate_live_place: (slot, Promoted::Scope(Environment::Activation(arguments, locals), places, id, owned)) =>
        Promoted::Scope(Environment::Activation(arguments, map::update(locals, slot, ValueData::PlaceReference(id))),
            map::update(places, id, map::get(locals, slot)), id + 1, list::concat(owned, list::item(Binding::Place(slot, id))));
}

#[k::function(partial, internal)]
pub fn RestoreLocals(
    activation: k::Term<Activation>,
    owned: k::Term<List<OwnedPlace>>,
    places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Activation>;

k::equations! {
    for RestoreLocals;
    restore_values: (Environment::Activation(arguments, locals), owned, places) =>
        Environment::Activation(arguments, RestoreSlots(owned, locals, places));
}

#[k::function(partial)]
fn RestoreSlots(
    owned: k::Term<List<OwnedPlace>>,
    locals: k::Term<Map<Int, RuntimeValue>>,
    places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>>;

k::equations! {
    for RestoreSlots;
    restore_next: ([Binding::Place(slot, id), rest @ ..], locals, places) =>
        RestoreSlots(rest, map::update(locals, slot, map::get(places, id)), places);
    all_restored: ([], locals, _) => locals;
}

#[k::function(total, internal)]
pub fn ReleasePlaces(
    owned: k::Term<List<OwnedPlace>>,
    places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>>;

k::equations! {
    for ReleasePlaces;
    release_next: ([Binding::Place(_, id), rest @ ..], places) => ReleasePlaces(rest, map::remove(places, id));
    all_released: ([], places) => places;
}
