//! Live mutable bindings shared between a lexical activation and its handlers.

use super::{Activation, Environment};
use crate::image::{CompiledHandler, HandlerCode, RuntimeValue, ValueData};
use k::builtin::{Bool, Int, List, Map, list, map};
use starstream_typed_ast::effect::{Capture, CaptureSource};

k::sorts! { Promotion; }

#[k::constructors(sort = Promotion, result = k::KResult, internal)]
pub enum Promoted {
    #[k::syntax("#promotedPlaces({activation}, {places}, {next}, {owned})")]
    Scope {
        activation: Activation,
        places: Map<Int, RuntimeValue>,
        next: Int,
        owned: Map<Int, Int>,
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

#[k::function(total, internal)]
pub fn IsMoved(value: k::Term<RuntimeValue>) -> k::Term<Bool>;

k::equations! {
    for IsMoved;
    moved: (ValueData::Moved()) => true;
    #[k::equation(owise)]
    present: (_) => false;
}

#[k::function(total, internal)]
pub fn IsBorrowed(value: k::Term<RuntimeValue>) -> k::Term<Bool>;

k::equations! {
    for IsBorrowed;
    borrowed: (ValueData::Borrowed(_)) => true;
    #[k::equation(owise)]
    owned: (_) => false;
}

/// `value` with each handle it holds, itself included, replaced by `#movedHandle`.
#[k::function(total, internal)]
pub fn MovedHandles(value: k::Term<RuntimeValue>) -> k::Term<RuntimeValue>;

k::equations! {
    for MovedHandles;
    moved_resource_handle: (ValueData::Handle(_, _)) => ValueData::Moved();
    moved_token_handle: (ValueData::TokenHandle(_)) => ValueData::Moved();
    moved_tuple_handles: (ValueData::Tuple(values)) => ValueData::Tuple(MovedHandlesIn(values));
    moved_record_handles: (ValueData::Record(values)) => ValueData::Record(MovedHandlesIn(values));
    moved_variant_handles: (ValueData::Variant(index, values)) => ValueData::Variant(index, MovedHandlesIn(values));
    #[k::equation(owise)]
    no_handles: (value) => value;
}

#[k::function(total)]
fn MovedHandlesIn(values: k::Term<List<RuntimeValue>>) -> k::Term<List<RuntimeValue>>;

k::equations! {
    for MovedHandlesIn;
    next_moved_handles: ([value, rest @ ..]) => list::concat(list::item(MovedHandles(value)), MovedHandlesIn(rest));
    all_moved_handles: (values @ []) => values;
}

/// The tuple element or record field at `path` in `value`.
#[k::function(partial, internal)]
pub fn ValueAt(value: k::Term<RuntimeValue>, path: k::Term<List<Int>>) -> k::Term<RuntimeValue>;

k::equations! {
    for ValueAt;
    value_here: (value, []) => value;
    tuple_value_at: (ValueData::Tuple(values), [index, rest @ ..]) => ValueAt(list::get(values, index), rest);
    record_value_at: (ValueData::Record(values), [index, rest @ ..]) => ValueAt(list::get(values, index), rest);
}

/// `value` with the handles held at `path` replaced by `#movedHandle`.
#[k::function(partial, internal)]
pub fn MoveAt(value: k::Term<RuntimeValue>, path: k::Term<List<Int>>) -> k::Term<RuntimeValue>;

k::equations! {
    for MoveAt;
    move_here: (value, []) => MovedHandles(value);
    tuple_move_at: (ValueData::Tuple(values), [index, rest @ ..]) =>
        ValueData::Tuple(list::update(values, index, MoveAt(list::get(values, index), rest)));
    record_move_at: (ValueData::Record(values), [index, rest @ ..]) =>
        ValueData::Record(list::update(values, index, MoveAt(list::get(values, index), rest)));
}

#[k::function(partial, internal)]
pub fn CurrentValue(value: k::Term<RuntimeValue>, places: k::Term<Map<Int, RuntimeValue>>) -> k::Term<RuntimeValue>;

k::equations! {
    for CurrentValue;
    refer_to_live_place: (ValueData::PlaceReference(id), places) => map::get(places, id);
    borrowed_value: (ValueData::Borrowed(value), _) => value;
    #[k::equation(owise)]
    direct_value: (value, _) => value;
}

#[k::function(partial, internal)]
pub fn StorePlace(
    reference: k::Term<RuntimeValue>, value: k::Term<RuntimeValue>, places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>>;

k::equations! {
    for StorePlace;
    update_live_place: (ValueData::PlaceReference(id), value, places) => map::update(places, id, value);
}

#[k::function(partial, internal)]
pub fn PromoteHandlers(
    handlers: k::Term<List<HandlerCode>>, index: k::Term<Int>, state: k::Term<Promotion>,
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
fn PromoteCaptures(captures: k::Term<List<CaptureSource>>, state: k::Term<Promotion>) -> k::Term<Promotion>;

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
            map::update(places, id, map::get(locals, slot)), id + 1, map::update(owned, slot, id));
}

#[k::function(partial, internal)]
pub fn RestoreLocals(
    activation: k::Term<Activation>, owned: k::Term<Map<Int, Int>>, places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Activation>;

k::equations! {
    for RestoreLocals;
    restore_values: (Environment::Activation(arguments, locals), owned, places) =>
        Environment::Activation(arguments, RestoreSlots(map::keys_list(owned), locals, owned, places));
}

#[k::function(partial)]
fn RestoreSlots(
    slots: k::Term<List<Int>>, locals: k::Term<Map<Int, RuntimeValue>>, owned: k::Term<Map<Int, Int>>,
    places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>>;

k::equations! {
    for RestoreSlots;
    restore_next: ([slot, rest @ ..], locals, owned, places) =>
        RestoreSlots(rest, map::update(locals, slot, map::get(places, map::get(owned, slot))), owned, places);
    all_restored: ([], locals, _, _) => locals;
}

#[k::function(partial, internal)]
pub fn ReleasePlaces(
    owned: k::Term<Map<Int, Int>>, places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>> {
    ReleaseSlots(map::keys_list(owned), owned, places)
}

#[k::function(partial)]
fn ReleaseSlots(
    slots: k::Term<List<Int>>, owned: k::Term<Map<Int, Int>>, places: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Map<Int, RuntimeValue>>;

k::equations! {
    for ReleaseSlots;
    release_next: ([slot, rest @ ..], owned, places) => ReleaseSlots(rest, owned, map::remove(places, map::get(owned, slot)));
    all_released: ([], _, places) => places;
}
