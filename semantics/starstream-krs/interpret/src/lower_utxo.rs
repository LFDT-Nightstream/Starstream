//! Lower checked UTXO declarations to the guest's executable instructions.

use crate::image::{
    AggregateType, Capabilities, Capability, Entries, Entrypoints, Image, Program, Storage,
    StorageFields,
};
use crate::lower::{BodyYields, Context, Exit, LowerAt, LowerTypedBody, RuntimeResult};
use k::builtin::{Int, List, kequal, list, string};
use starstream_syntax::Integer;
use starstream_typed_ast::call::DeclarationId;
use starstream_typed_ast::utxo::{
    ResourceMethod, StorageField, TypedResourceMethod, TypedStorageField, TypedUtxoPart, UtxoPart,
};
use starstream_typed_ast::{Definition, TypedDefinition};

k::sorts! { LoweredEntries; }

#[k::constructors(sort = LoweredEntries, result = k::KResult, internal)]
pub enum ResourceEntries {
    #[k::syntax("#loweredResourceEntries({constructors}, {methods})")]
    Entries {
        constructors: Entrypoints,
        methods: Entrypoints,
    },
}

#[k::function(partial, internal)]
pub fn LowerResources(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
) -> k::Term<Program>;

k::equations! {
    for LowerResources;
    #[k::requires(index < list::size(definitions))]
    next_definition: (definitions, index) =>
        LowerResource(list::get(definitions, index), LowerResources(definitions, index + 1));
    #[k::requires(index == list::size(definitions))]
    end_of_definitions: (definitions, index) => Image::End();
}

#[k::function(partial, internal)]
pub fn LowerResource(
    definition: k::Term<TypedDefinition>,
    rest: k::Term<Program>,
) -> k::Term<Program>;

k::equations! {
    for LowerResource;
    host_imports: (Definition::HostImports(_), next) => next;
    path_dependency: (Definition::PathDependency(_, _), next) => next;
    contract_declaration: (Definition::Contract(), next) => next;
    utxo_definition: (Definition::Utxo(name, fields, parts), next) =>
        ResourceImage(name, LowerFields(fields, 0),
            LowerParts(parts, 0, 1, parts), next);
    token_definition: (Definition::Token(_, _, _), next) => next;
    script_definition: (Definition::Script(_, _, _, _), next) => next;
    helper_definition: (Definition::Helper(_, _, _, _), next) => next;
    event_definition: (Definition::Event(_, _), next) => next;
    effect_definition: (Definition::Effect(_, _, _), next) => next;
    test_definition: (Definition::Test(_, _), next) => next;
    abi_definition: (Definition::Abi(_, _), next) => next;
    aggregate_definition: (Definition::Aggregate(_, _), next) => next;
}

#[k::function(total, internal)]
pub fn ResourceImage(
    name: k::Term<string::String>,
    fields: k::Term<StorageFields>,
    entries: k::Term<LoweredEntries>,
    rest: k::Term<Program>,
) -> k::Term<Program>;

k::equations! {
    for ResourceImage;
    lowered_resource: (name, fields, ResourceEntries::Entries(constructors, methods), next) =>
        Image::Resource(name, fields, constructors, methods, next);
}

#[k::function(partial, internal)]
pub fn LowerFields(
    fields: k::Term<List<TypedStorageField>>,
    index: k::Term<Int>,
) -> k::Term<StorageFields>;

#[k::function(partial, internal)]
pub fn LowerField(
    field: k::Term<TypedStorageField>,
    next: k::Term<StorageFields>,
) -> k::Term<StorageFields>;

k::equations! {
    for LowerFields;
    #[k::requires(index < list::size(fields))]
    next_field: (fields, index) => LowerField(list::get(fields, index), LowerFields(fields, index + 1));
    #[k::requires(index == list::size(fields))]
    all_fields: (fields, index) => Storage::End();
}

k::equations! {
    for LowerField;
    integer_storage: (StorageField::Field(name, Integer::I64()), next) => Storage::Field(name, next);
    #[k::equation(owise)]
    typed_storage: (StorageField::Field(name, ty), next) => Storage::TypedField(name, ty, next);
}

#[k::function(partial, internal)]
pub fn LowerParts(
    parts: k::Term<List<TypedUtxoPart>>,
    index: k::Term<Int>,
    point: k::Term<Int>,
    scope: k::Term<List<TypedUtxoPart>>,
) -> k::Term<LoweredEntries>;

#[k::function(partial, internal)]
pub fn LowerPart(
    part: k::Term<TypedUtxoPart>,
    point: k::Term<Int>,
    scope: k::Term<List<TypedUtxoPart>>,
    rest: k::Term<LoweredEntries>,
) -> k::Term<LoweredEntries>;

#[k::function(partial, internal)]
pub fn PartYields(part: k::Term<TypedUtxoPart>) -> k::Term<Int>;

k::equations! {
    for LowerParts;
    #[k::requires(index < list::size(parts))]
    next_part: (parts, index, point, scope) =>
        LowerPart(list::get(parts, index), point, scope,
            LowerParts(parts, index + 1, point + PartYields(list::get(parts, index)), scope));
    #[k::requires(index == list::size(parts))]
    no_more_parts: (parts, index, _, _) => ResourceEntries::Entries(Entries::End(), Entries::End());
}

k::equations! {
    for PartYields;
    constructor_part: (UtxoPart::Constructor(_, _, body)) => BodyYields(body);
    no_private_yields: (UtxoPart::PrivateMethod(_, _)) => 0;
    other_part_public: (UtxoPart::PublicMethod(_)) => 0;
    other_part_abi: (UtxoPart::AbiImplementation(_, _, _)) => 0;
}

k::equations! {
    for LowerPart;
    constructor: (UtxoPart::Constructor(name, parameters, body), point, scope, ResourceEntries::Entries(ctors, methods)) =>
        ResourceEntries::Entries(
            Entries::Member(name, parameters, AggregateType::Unit(), LowerAt(body, AggregateType::Unit(), Exit::Return(), 1, Context::Constructor(scope, point)), ctors), methods);
    private_method_is_lexical: (UtxoPart::PrivateMethod(_, _), _, _, rest) => rest;
    public_method: (UtxoPart::PublicMethod(method), _, _, ResourceEntries::Entries(ctors, methods)) =>
        ResourceEntries::Entries(ctors, LowerMethod(method, methods));
    // IndexAbiMethod links implementations separately by declaration.
    implemented_methods: (UtxoPart::AbiImplementation(_, _, _), _, _, rest) => rest;
}

#[k::function(partial, internal)]
pub fn LowerMethod(
    method: k::Term<TypedResourceMethod>,
    next: k::Term<Entrypoints>,
) -> k::Term<Entrypoints>;

k::equations! {
    for LowerMethod;
    method_entry: (ResourceMethod::Method(name, parameters, result, body), next) =>
        Entries::Member(name, parameters, RuntimeResult(result), LowerTypedBody(body, result), next);
}

#[k::function(partial, internal)]
pub fn YieldMethods(
    parts: k::Term<List<TypedUtxoPart>>,
    index: k::Term<Int>,
    abis: k::Term<List<DeclarationId>>,
) -> k::Term<Capabilities>;

#[k::function(partial)]
fn AdvertiseImplementation(
    parts: k::Term<List<TypedUtxoPart>>,
    index: k::Term<Int>,
    abi: k::Term<DeclarationId>,
    next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(partial)]
fn AdvertisePart(
    part: k::Term<TypedUtxoPart>,
    parts: k::Term<List<TypedUtxoPart>>,
    next_part: k::Term<Int>,
    selected: k::Term<DeclarationId>,
    next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(partial)]
fn AdvertiseMethodOrder(
    names: k::Term<List<string::String>>,
    index: k::Term<Int>,
    next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(partial)]
fn PublicCapabilities(
    parts: k::Term<List<TypedUtxoPart>>,
    index: k::Term<Int>,
) -> k::Term<Capabilities>;

#[k::function(total)]
fn AdvertisePublicPart(
    part: k::Term<TypedUtxoPart>,
    next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

k::equations! {
    for YieldMethods;
    #[k::requires(index < list::size(abis))]
    next_abi: (parts, index, abis) =>
        AdvertiseImplementation(parts, 0, list::get(abis, index), YieldMethods(parts, index + 1, abis));
    #[k::requires(index == list::size(abis))]
    after_yielded_abis: (parts, index, abis) => PublicCapabilities(parts, 0);
}

k::equations! {
    for AdvertiseImplementation;
    #[k::requires(index < list::size(parts))]
    candidate_implementation: (parts, index, abi, next) =>
        AdvertisePart(list::get(parts, index), parts, index + 1, abi, next);
}

k::equations! {
    for AdvertisePart;
    #[k::requires(kequal::eq(abi, selected))]
    exact_implemented_abi: (UtxoPart::AbiImplementation(abi, _, method_order), _, _, selected, next) =>
        Capability::Abi(abi, method_order, next);
    #[k::equation(owise)]
    find_selected_abi: (_, parts, index, selected, next) =>
        AdvertiseImplementation(parts, index, selected, next);
}

// The existing storage and trace projections publish the ordered method
// spellings. Runtime authorization always uses the qualified capabilities.
#[k::function(partial, internal)]
pub fn MethodNames(methods: k::Term<Capabilities>) -> k::Term<Capabilities>;

k::equations! {
    for MethodNames;
    no_capabilities: Capability::End() => Capability::End();
    public_name: Capability::Method(name, rest) => Capability::Method(name, MethodNames(rest));
    abi_names: Capability::Abi(_, names, rest) => AdvertiseMethodOrder(names, 0, MethodNames(rest));
}

k::equations! {
    for AdvertiseMethodOrder;
    #[k::requires(index < list::size(names))]
    advertise_method: (names, index, next) =>
        Capability::Method(list::get(names, index), AdvertiseMethodOrder(names, index + 1, next));
    #[k::requires(index == list::size(names))]
    all_advertised: (names, index, next) => next;
}

k::equations! {
    for PublicCapabilities;
    #[k::requires(index < list::size(parts))]
    next_public_part: (parts, index) =>
        AdvertisePublicPart(list::get(parts, index), PublicCapabilities(parts, index + 1));
    #[k::requires(index == list::size(parts))]
    all_public_parts: (parts, index) => Capability::End();
}

k::equations! {
    for AdvertisePublicPart;
    advertise_public_method: (UtxoPart::PublicMethod(ResourceMethod::Method(name, _, _, _)), next) => Capability::Method(name, next);
    #[k::equation(owise)]
    skip_nonpublic_member: (_, next) => next;
}
