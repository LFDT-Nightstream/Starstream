//! Restore a guest suspension from checked declarations and backend-owned state.

use super::Environment;
use super::invocation::ValidArguments;
use super::utxo::{Frame, Instance, Lifecycle, Resource};
use crate::image::{
    Capabilities, Code, CompiledVariant, Entries, Entrypoints, HandlerCode, HasDeclaration,
    Instruction, Integer, LinkedDeclaration, LinkedEntry, LookupDeclaration, Operand, Program,
    RuntimeValue, Storage, StorageFields, ValueData, ValueType, VariantBranch,
};
use crate::lower_utxo::MethodNames;
use crate::value::ValueMatchesType;
use k::builtin::{Bool, Int, List, Map, bool, list, map, string};
use starstream_typed_ast::TypedParameter;
use starstream_typed_ast::aggregate::{Binding, TypedVariantBinding};
use starstream_typed_ast::call::DeclarationId;

k::sorts! { HydratedInput; Hydration; SuspensionPoint; ResourceOutcome; SavedSlot; }

#[k::constructors(sort = HydratedInput, result = k::KResult)]
pub enum Input {
    #[k::syntax("guestSnapshot({id}, {resource}, {point}, {storage}, {arguments}, {locals})")]
    Snapshot {
        id: Int,
        resource: DeclarationId,
        point: Int,
        storage: Map<string::String, RuntimeValue>,
        arguments: List<RuntimeValue>,
        locals: Map<Int, RuntimeValue>,
    },
}

#[k::constructors(sort = Hydration, result = k::KResult, internal)]
pub enum Loaded {
    #[k::syntax("#hydrated({instance})")]
    Valid { instance: Instance },
    #[k::syntax("#invalidSnapshot({reason})")]
    Invalid { reason: string::String },
}

#[k::constructors(sort = SuspensionPoint, result = k::KResult, internal)]
pub enum Point {
    #[k::syntax("#pointFound({methods}, {body}, {slots})")]
    Found {
        methods: Capabilities,
        body: Code,
        slots: List<SavedSlot>,
    },
    #[k::syntax("#constructorPoint({parameters}, {resolved})")]
    Selected {
        parameters: List<TypedParameter>,
        resolved: SuspensionPoint,
    },
    #[k::syntax("#pointMissing")]
    Missing(),
}

#[k::constructors(sort = SavedSlot, result = k::KResult, internal)]
pub enum Slot {
    #[k::syntax("#savedSlot({index}, {ty})")]
    Required { index: Int, ty: ValueType },
}

#[k::constructors(sort = ResourceOutcome, result = k::KResult, internal)]
pub enum View {
    #[k::syntax("#liveResource({resource}, {point}, {storage}, {methods}, {arguments}, {locals})")]
    Live {
        resource: DeclarationId,
        point: Int,
        storage: Map<string::String, RuntimeValue>,
        methods: Capabilities,
        arguments: List<RuntimeValue>,
        locals: Map<Int, RuntimeValue>,
    },
    #[k::syntax("#retiredResource({resource})")]
    Retired { resource: DeclarationId },
}

#[k::function(partial, internal)]
pub fn Hydrate(image: k::Term<Program>, snapshot: k::Term<HydratedInput>) -> k::Term<Hydration>;

#[k::function(total, internal)]
pub fn NextIdentity(current: k::Term<Int>, loaded: k::Term<Int>) -> k::Term<Int> {
    if current > loaded {
        current
    } else {
        loaded + 1
    }
}

#[k::function(partial, internal)]
pub fn Restore(
    entry: k::Term<LinkedDeclaration>,
    snapshot: k::Term<HydratedInput>,
) -> k::Term<Hydration>;

#[k::function(partial, internal)]
pub fn FindPoint(entries: k::Term<Entrypoints>, point: k::Term<Int>) -> k::Term<SuspensionPoint>;

#[k::function(partial, internal)]
pub fn SearchPoint(body: k::Term<Code>, point: k::Term<Int>) -> k::Term<SuspensionPoint>;

#[k::function(partial, internal)]
pub fn FirstPoint(
    parameters: k::Term<List<TypedParameter>>,
    found: k::Term<SuspensionPoint>,
    entries: k::Term<Entrypoints>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

#[k::function(partial, internal)]
pub fn BuildSuspension(
    point: k::Term<SuspensionPoint>,
    snapshot: k::Term<HydratedInput>,
) -> k::Term<Hydration>;

#[k::function(partial, internal)]
pub fn ValidStorage(
    storage: k::Term<Map<string::String, RuntimeValue>>,
    fields: k::Term<StorageFields>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn ValidStorageField(
    storage: k::Term<Map<string::String, RuntimeValue>>,
    name: k::Term<string::String>,
    ty: k::Term<ValueType>,
    rest: k::Term<StorageFields>,
) -> k::Term<Bool>;

k::equations! {
    for Hydrate;
    #[k::requires(HasDeclaration(image, resource))]
    found: (image, Input::Snapshot(id, resource, point, fields, args, locals)) =>
        Restore(LookupDeclaration(image, resource), Input::Snapshot(id, resource, point, fields, args, locals));
    #[k::requires(!HasDeclaration(image, resource))]
    unknown_resource: (image, Input::Snapshot(_, resource, _, _, _, _)) => Loaded::Invalid("unknown-resource-export");
}

k::equations! {
    for Restore;
    #[k::requires(ValidStorage(storage, fields))]
    validated: (LinkedEntry::Resource(fields, constructors, _), Input::Snapshot(id, resource, point, storage, args, locals)) =>
        BuildSuspension(FindPoint(constructors, point), Input::Snapshot(id, resource, point, storage, args, locals));
    #[k::equation(owise)]
    invalid_storage: (_, _) => Loaded::Invalid("invalid-resource-storage");
}

k::equations! {
    for ValidStorage;
    legacy_integer_field: (storage, Storage::Field(name, rest)) => ValidStorageField(storage, name, Integer::I64(), rest);
    typed_storage_field: (storage, Storage::TypedField(name, ty, rest)) => ValidStorageField(storage, name, ty, rest);
    all_fields: (storage, Storage::End()) => map::size(storage) == 0;
}

k::equations! {
    for ValidStorageField;
    #[k::requires(map::in_keys(name, storage))]
    valid_field: (storage, name, ty, rest) =>
        bool::and(ValueMatchesType(ty, map::get(storage, name)), ValidStorage(map::remove(storage, name), rest));
    #[k::requires(!map::in_keys(name, storage))]
    missing_field: (storage, name, _, _) => false;
}

k::equations! {
    for FindPoint;
    no_constructor: (Entries::End(), _) => Point::Missing();
    try_typed_constructor: (Entries::Member(_, parameters, _, body, rest), point) => FirstPoint(parameters, SearchPoint(body, point), rest, point);
}

k::equations! {
    for FirstPoint;
    found_point: (parameters, found @ Point::Found(_, _, _), _, _) => Point::Selected(parameters, found);
    next_constructor: (_, Point::Missing(), entries, point) => FindPoint(entries, point);
}

k::equations! {
    for SearchPoint;
    #[k::requires(point == selected)]
    matched_yield: (Instruction::Suspend(point, methods, body), selected) => Point::Found(methods, body, []);
    #[k::requires(point != selected)]
    other_yield: (Instruction::Suspend(point, _, body), selected) => SearchPoint(body, selected);
    skip_store: (Instruction::Store(_, _, body), selected) => SearchPoint(body, selected);
    skip_discard: (Instruction::Discard(_, body), selected) => SearchPoint(body, selected);
    require_local_assignment: (Instruction::SetLocal(slot, ty, _, body), selected) =>
        RequireSlots(SearchPoint(body, selected), [Slot::Required(slot, ty)]);
    skip_script_call: (Instruction::Call(_, _, _, body), selected) => SearchPoint(body, selected);
    require_host_result: (Instruction::HostCall(_, _, ty, slot, body), selected) =>
        RequireSlots(SearchPoint(body, selected), [Slot::Required(slot, ty)]);
    search_try: (Instruction::Try(subject, handlers, next), selected) =>
        SearchAfterTry(SearchPoint(subject, selected), handlers, next, selected);
    search_variant_arms: (Instruction::MatchVariant(_, arms), selected) => SearchVariantPoints(arms, selected);
    search_branch: (Instruction::Branch(_, yes, no), selected) =>
        MergePoints(SearchPoint(yes, selected), SearchPoint(no, selected));
    search_while: (Instruction::While(condition, body, next), selected) =>
        SearchAfterWhile(SearchPoint(body, selected), condition, body, next, selected);
    search_prepared_while: (Instruction::WhilePrepared(test, slot, body, next), selected) =>
        SearchAfterPreparedWhile(
            MergePoints(SearchPoint(test, selected), SearchPoint(body, selected)), test, slot, body, next, selected);
    #[k::equation(owise)]
    no_suspension: (_, _) => Point::Missing();
}

// Lowering copies the continuation after a conditional into both arms.
// At a shared point, require only the slots assigned on every incoming path.
#[k::function(partial)]
fn MergePoints(
    left: k::Term<SuspensionPoint>,
    right: k::Term<SuspensionPoint>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for MergePoints;
    found_only_on_left: (found @ Point::Found(_, _, _), Point::Missing()) => found;
    use_other_path: (Point::Missing(), other) => other;
    common_continuation: (Point::Found(methods, code, left), Point::Found(_, _, right)) =>
        Point::Found(methods, code, SharedSlots(left, right));
}

#[k::function(partial)]
fn SharedSlots(
    left: k::Term<List<SavedSlot>>,
    right: k::Term<List<SavedSlot>>,
) -> k::Term<List<SavedSlot>>;

k::equations! {
    for SharedSlots;
    no_more_slots: ([], _) => [];
    #[k::requires(list::contains(slot, right))]
    both_paths: ([slot, rest @ ..], right) =>
        list::concat(list::item(slot), SharedSlots(rest, right));
    #[k::requires(!list::contains(slot, right))]
    one_path: ([slot, rest @ ..], right) => SharedSlots(rest, right);
}

// Hydration reconstructs the same code as suspension, without retaining
// the previous caller's dynamic effect stack.
#[k::function(partial)]
fn SearchAfterTry(
    found: k::Term<SuspensionPoint>,
    handlers: k::Term<List<HandlerCode>>,
    next: k::Term<Code>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for SearchAfterTry;
    restore_try_point: (Point::Found(methods, suffix, slots), handlers, next, _) =>
        Point::Found(methods, Instruction::Try(suffix, handlers, next), slots);
    try_after_scope: (Point::Missing(), _, next, point) => SearchPoint(next, point);
}

// Search the suffix after the loop only if the point is missing inside it.
// Wrap the saved suffix so resumption installs enclosing loop frames first.
#[k::function(partial)]
fn SearchAfterWhile(
    found: k::Term<SuspensionPoint>,
    condition: k::Term<Operand>,
    body: k::Term<Code>,
    next: k::Term<Code>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for SearchAfterWhile;
    restore_while_point: (Point::Found(methods, suffix, slots), condition, body, next, _) =>
        Point::Found(methods, Instruction::RestoreWhile(suffix, condition, body, next), slots);
    try_after_while: (Point::Missing(), _, _, next, point) => SearchPoint(next, point);
}

#[k::function(partial)]
fn SearchAfterPreparedWhile(
    found: k::Term<SuspensionPoint>,
    test: k::Term<Code>,
    slot: k::Term<Int>,
    body: k::Term<Code>,
    next: k::Term<Code>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for SearchAfterPreparedWhile;
    restore_prepared_while_point: (Point::Found(methods, suffix, slots), test, slot, body, next, _) =>
        Point::Found(methods, Instruction::RestorePreparedWhile(suffix, test, slot, body, next), slots);
    try_after_prepared_while: (Point::Missing(), _, _, _, next, point) => SearchPoint(next, point);
}

#[k::function(partial)]
fn SearchVariantPoints(
    arms: k::Term<List<VariantBranch>>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for SearchVariantPoints;
    no_arm_point: ([], _) => Point::Missing();
    search_current_variant: ([CompiledVariant::Case(_, bindings, body), rest @ ..], point) =>
        MergePoints(RequireSlots(SearchPoint(body, point), VariantSlots(bindings)), SearchVariantPoints(rest, point));
    search_default_variant: ([CompiledVariant::Default(body), rest @ ..], point) =>
        MergePoints(SearchPoint(body, point), SearchVariantPoints(rest, point));
}

// Collect required slots only on the path to the selected point. A prepared
// operand uses a negative key, disjoint from source locals. Do not inspect
// the suffix, whose assignments have not executed yet.
#[k::function(partial)]
fn RequireSlots(
    found: k::Term<SuspensionPoint>,
    required: k::Term<List<SavedSlot>>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for RequireSlots;
    require_at_point: (Point::Found(methods, code, slots), required) =>
        Point::Found(methods, code, list::concat(required, slots));
    unrelated_path: (Point::Missing(), _) => Point::Missing();
}

#[k::function(partial)]
fn VariantSlots(bindings: k::Term<List<TypedVariantBinding>>) -> k::Term<List<SavedSlot>>;

k::equations! {
    for VariantSlots;
    field_slot: ([Binding::Field(_, slot, ty), rest @ ..]) =>
        list::concat(list::item(Slot::Required(slot, ty)), VariantSlots(rest));
    nested_slots: ([Binding::NestedVariant(_, _, _, nested), rest @ ..]) =>
        list::concat(VariantSlots(nested), VariantSlots(rest));
    no_slots: [] => [];
}

#[k::function(partial)]
fn ValidSlots(
    slots: k::Term<List<SavedSlot>>,
    locals: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Bool>;

k::equations! {
    for ValidSlots;
    #[k::requires(map::in_keys(slot, locals))]
    typed_slot: ([Slot::Required(slot, ty), rest @ ..], locals) =>
        bool::and(ValueMatchesType(ty, map::get(locals, slot)), ValidSlots(rest, locals));
    #[k::requires(!map::in_keys(slot, locals))]
    missing_slot: ([Slot::Required(slot, _), ..], locals) => false;
    all_slots: ([], _) => true;
}

// Conditional tails can share a point while leaving different dead slots.
// No slot, including one outside the shared set, may import a live identity.
#[k::function(partial)]
fn PortableLocals(values: k::Term<List<RuntimeValue>>) -> k::Term<Bool>;

#[k::function(partial)]
fn PortableValue(value: k::Term<RuntimeValue>) -> k::Term<Bool>;

k::equations! {
    for PortableLocals;
    empty: [] => true;
    next: [head, tail @ ..] => PortableValue(head) && PortableLocals(tail);
}

k::equations! {
    for PortableValue;
    resource_pointer: ValueData::Handle(_, _) => false;
    token_pointer: ValueData::TokenHandle(_) => false;
    activation_pointer: ValueData::PlaceReference(_) => false;
    tuple: ValueData::Tuple(values) => PortableLocals(values);
    record: ValueData::Record(values) => PortableLocals(values);
    variant: ValueData::Variant(_, values) => PortableLocals(values);
    #[k::equation(owise)]
    scalar: _ => true;
}

#[k::function(partial)]
fn PortableSlots(locals: k::Term<Map<Int, RuntimeValue>>) -> k::Term<Bool>;

k::equations! {
    for PortableSlots;
    #[k::requires(!PortableValue(value))]
    contains_pointer: (map![_ -> value, ..]) => false;
    #[k::equation(owise)]
    all_portable: (_) => true;
}

#[k::function(partial)]
fn ValidActivation(
    parameters: k::Term<List<TypedParameter>>,
    args: k::Term<List<RuntimeValue>>,
    slots: k::Term<List<SavedSlot>>,
    locals: k::Term<Map<Int, RuntimeValue>>,
) -> k::Term<Bool> {
    ValidArguments(parameters, args, map::empty(), map::empty())
        && ValidSlots(slots, locals)
        && PortableSlots(locals)
}

k::equations! {
    for BuildSuspension;
    // Snapshot data cannot depend on handles from another activation.
    #[k::requires(ValidActivation(parameters, args, slots, locals))]
    saved_yield: (Point::Selected(parameters, Point::Found(methods, body, slots)), Input::Snapshot(_, resource, point, storage, args, locals)) =>
        Loaded::Valid(Resource::LinkedInstance(resource, storage,
            Lifecycle::Suspended(Frame::Continuation(point, methods, body, Environment::Activation(args, locals)))));
    #[k::requires(!ValidActivation(parameters, args, slots, locals))]
    invalid_frame: (Point::Selected(parameters, Point::Found(_, _, slots)), Input::Snapshot(_, _, _, _, args, locals)) =>
        Loaded::Invalid("invalid-suspension-activation");
    missing_yield: (Point::Missing(), _) => Loaded::Invalid("unknown-suspension-point");
}

// Called after execution returns, when no constructor remains running.
#[k::function(partial, internal)]
pub fn ResourceView(instance: k::Term<Instance>) -> k::Term<ResourceOutcome>;

#[k::function(partial, internal)]
pub fn ResourceViews(
    instances: k::Term<Map<Int, Instance>>,
    next_identity: k::Term<Int>,
) -> k::Term<Map<Int, ResourceOutcome>> {
    CollectResourceViews(instances, 0, next_identity)
}

#[k::function(partial, internal)]
pub fn CollectResourceViews(
    instances: k::Term<Map<Int, Instance>>,
    id: k::Term<Int>,
    limit: k::Term<Int>,
) -> k::Term<Map<Int, ResourceOutcome>>;

k::equations! {
    for ResourceView;
    saved_view: (Resource::LinkedInstance(resource, storage,
        Lifecycle::Suspended(Frame::Continuation(point, methods, _, Environment::Activation(args, locals))))) =>
        View::Live(resource, point, storage, MethodNames(methods), args, locals);
    retired_view: (Resource::LinkedInstance(resource, _, Lifecycle::Retired())) => View::Retired(resource);
}

k::equations! {
    for CollectResourceViews;
    #[k::requires(id < limit && map::in_keys(id, instances))]
    next_handle: (instances, id, limit) =>
        map::update(CollectResourceViews(instances, id + 1, limit), id,
            ResourceView(map::get(instances, id)));
    #[k::requires(id < limit && !map::in_keys(id, instances))]
    skip_missing_handle: (instances, id, limit) =>
        CollectResourceViews(instances, id + 1, limit);
    #[k::requires(id >= limit)]
    no_more_handles: (_, id, limit) => map::empty();
}
