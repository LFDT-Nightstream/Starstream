//! Restore a guest suspension from checked declarations and backend-owned state.

use super::Environment;
use super::utxo::{Frame, Instance, Lifecycle, Resource};
use crate::image::{
    Capabilities, Code, CompiledVariant, Entries, Entrypoints, HandlerCode, HasDeclaration,
    Instruction, Integer, LinkedDeclaration, LinkedEntry, LookupDeclaration, Operand, Program,
    RuntimeValue, Storage, StorageFields, ValueType, VariantBranch,
};
use crate::value::ValueMatchesType;
use k::builtin::{Bool, Int, List, Map, bool, map, string};
use starstream_typed_ast::call::DeclarationId;

k::sorts! { HydratedInput; Hydration; SuspensionPoint; ResourceOutcome; }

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
    #[k::syntax("#pointFound({methods}, {body})")]
    Found { methods: Capabilities, body: Code },
    #[k::syntax("#pointMissing")]
    Missing(),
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
    found: k::Term<SuspensionPoint>,
    entries: k::Term<Entrypoints>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

#[k::function(total, internal)]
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
    validated: (LinkedEntry::Resource(fields, constructors), Input::Snapshot(id, resource, point, storage, args, locals)) =>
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
    try_typed_constructor: (Entries::Member(_, _, _, body, rest), point) => FirstPoint(SearchPoint(body, point), rest, point);
}

k::equations! {
    for FirstPoint;
    found_point: (Point::Found(methods, body), _, _) => Point::Found(methods, body);
    next_constructor: (Point::Missing(), entries, point) => FindPoint(entries, point);
}

k::equations! {
    for SearchPoint;
    #[k::requires(point == selected)]
    matched_yield: (Instruction::Suspend(point, methods, body), selected) => Point::Found(methods, body);
    #[k::requires(point != selected)]
    other_yield: (Instruction::Suspend(point, _, body), selected) => SearchPoint(body, selected);
    skip_store: (Instruction::Store(_, _, body), selected) => SearchPoint(body, selected);
    skip_discard: (Instruction::Discard(_, body), selected) => SearchPoint(body, selected);
    skip_local_assignment: (Instruction::SetLocal(_, _, body), selected) => SearchPoint(body, selected);
    skip_script_call: (Instruction::Call(_, _, _, body), selected) => SearchPoint(body, selected);
    skip_host_call: (Instruction::HostCall(_, _, _, _, body), selected) => SearchPoint(body, selected);
    search_try: (Instruction::Try(subject, handlers, next), selected) =>
        SearchAfterTry(SearchPoint(subject, selected), handlers, next, selected);
    search_variant_arms: (Instruction::MatchVariant(_, arms), selected) => SearchVariantPoints(arms, selected);
    search_branch: (Instruction::Branch(_, yes, no), selected) =>
        SearchOtherBranch(SearchPoint(yes, selected), no, selected);
    search_while: (Instruction::While(condition, body, next), selected) =>
        SearchAfterWhile(SearchPoint(body, selected), condition, body, next, selected);
    search_prepared_while: (Instruction::WhilePrepared(test, slot, body, next), selected) =>
        SearchAfterPreparedWhile(
            SearchOtherBranch(SearchPoint(test, selected), body, selected), test, slot, body, next, selected);
    #[k::equation(owise)]
    no_suspension: (_, _) => Point::Missing();
}

#[k::function(partial, internal)]
pub fn SearchOtherBranch(
    found: k::Term<SuspensionPoint>,
    other: k::Term<Code>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for SearchOtherBranch;
    preserve_found_point: (found @ Point::Found(_, _), _, _) => found;
    try_other_branch: (Point::Missing(), other, point) => SearchPoint(other, point);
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
    restore_try_point: (Point::Found(methods, suffix), handlers, next, _) =>
        Point::Found(methods, Instruction::Try(suffix, handlers, next));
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
    restore_while_point: (Point::Found(methods, suffix), condition, body, next, _) =>
        Point::Found(methods, Instruction::RestoreWhile(suffix, condition, body, next));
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
    restore_prepared_while_point: (Point::Found(methods, suffix), test, slot, body, next, _) =>
        Point::Found(methods, Instruction::RestorePreparedWhile(suffix, test, slot, body, next));
    try_after_prepared_while: (Point::Missing(), _, _, _, next, point) => SearchPoint(next, point);
}

#[k::function(partial)]
fn SearchVariantPoints(
    arms: k::Term<List<VariantBranch>>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

#[k::function(partial)]
fn SearchNextVariant(
    found: k::Term<SuspensionPoint>,
    rest: k::Term<List<VariantBranch>>,
    point: k::Term<Int>,
) -> k::Term<SuspensionPoint>;

k::equations! {
    for SearchVariantPoints;
    no_arm_point: ([], _) => Point::Missing();
    search_current_variant: ([CompiledVariant::Case(_, _, body), rest @ ..], point) =>
        SearchNextVariant(SearchPoint(body, point), rest, point);
    search_default_variant: ([CompiledVariant::Default(body), rest @ ..], point) =>
        SearchNextVariant(SearchPoint(body, point), rest, point);
}

k::equations! {
    for SearchNextVariant;
    preserve_variant_point: (found @ Point::Found(_, _), _, _) => found;
    search_next_variant: (Point::Missing(), rest, point) => SearchVariantPoints(rest, point);
}

k::equations! {
    for BuildSuspension;
    saved_yield: (Point::Found(methods, body), Input::Snapshot(_, resource, point, storage, args, locals)) =>
        Loaded::Valid(Resource::LinkedInstance(resource, storage,
            Lifecycle::Suspended(Frame::Continuation(point, methods, body, Environment::Activation(args, locals)))));
    missing_yield: (Point::Missing(), _) => Loaded::Invalid("unknown-suspension-point");
}

#[k::function(
    total,
    underspecified = "ResourceViews only observes instances after execution returns, when none remains Running",
    internal
)]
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
        View::Live(resource, point, storage, methods, args, locals);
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
