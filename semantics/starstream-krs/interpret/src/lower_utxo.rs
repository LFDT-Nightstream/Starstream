//! Lower checked UTXO declarations to the guest's executable instructions.

use crate::image::{
    Capabilities, Capability, Code, Entries, Entrypoints, Image, Instruction, Program,
    Storage, StorageFields,
};
use crate::lower::{LowerTypedBody, LowerTypedExpression};
use k::builtin::{Int, List, list, string};
use starstream_syntax::Integer;
use starstream_typed_ast::utxo::{
    ResourceMethod, StorageField, TypedResourceMethod, TypedStorageField, TypedUtxoPart,
    UtxoPart,
};
use starstream_typed_ast::{Body, Definition, Expr, TypedBody, TypedDefinition};

k::sorts! { LoweredEntries; }

#[k::constructors(sort = LoweredEntries, result = k::KResult, internal)]
pub enum ResourceEntries {
    #[k::syntax("#loweredResourceEntries({constructors}, {methods})")]
    Entries { constructors: Entrypoints, methods: Entrypoints },
}

#[k::function(partial, internal)]
pub fn LowerResources(
    definitions: k::Term<List<TypedDefinition>>, index: k::Term<Int>,
) -> k::Term<Program>;

k::equations! {
    for LowerResources;
    #[k::requires(index < list::size(definitions))]
    next_definition: (definitions, index) =>
        LowerResource(list::get(definitions, index), LowerResources(definitions, index + 1));
    #[k::requires(index == list::size(definitions))]
    end_of_definitions: (_, _) => Image::End();
}

#[k::function(partial, internal)]
pub fn LowerResource(definition: k::Term<TypedDefinition>, rest: k::Term<Program>) -> k::Term<Program>;

k::equations! {
    for LowerResource;
    host_imports: (Definition::HostImports(_), next) => next;
    path_dependency: (Definition::PathDependency(_, _), next) => next;
    contract_declaration: (Definition::Contract(), next) => next;
    utxo_definition: (Definition::Utxo(name, fields, parts), next) =>
        ResourceImage(name, LowerFields(fields, 0),
            LowerParts(parts, 0, 1, parts), next);
    script_definition: (Definition::Script(_, _, _, _), next) => next;
    abi_definition: (Definition::Abi(_, _), next) => next;
}

#[k::function(total, internal)]
pub fn ResourceImage(
    name: k::Term<string::String>, fields: k::Term<StorageFields>,
    entries: k::Term<LoweredEntries>, rest: k::Term<Program>,
) -> k::Term<Program>;

k::equations! {
    for ResourceImage;
    lowered_resource: (name, fields, ResourceEntries::Entries(constructors, methods), next) =>
        Image::Resource(name, fields, constructors, methods, next);
}

#[k::function(partial, internal)]
pub fn LowerFields(fields: k::Term<List<TypedStorageField>>, index: k::Term<Int>) -> k::Term<StorageFields>;

#[k::function(partial, internal)]
pub fn LowerField(field: k::Term<TypedStorageField>, next: k::Term<StorageFields>) -> k::Term<StorageFields>;

k::equations! {
    for LowerFields;
    #[k::requires(index < list::size(fields))]
    next_field: (fields, index) => LowerField(list::get(fields, index), LowerFields(fields, index + 1));
    #[k::requires(index == list::size(fields))]
    all_fields: (_, _) => Storage::End();
}

k::equations! {
    for LowerField;
    integer_storage: (StorageField::Field(name, Integer::I64()), next) => Storage::Field(name, next);
}

#[k::function(partial, internal)]
pub fn LowerParts(
    parts: k::Term<List<TypedUtxoPart>>, index: k::Term<Int>, point: k::Term<Int>,
    scope: k::Term<List<TypedUtxoPart>>,
) -> k::Term<LoweredEntries>;

#[k::function(partial, internal)]
pub fn LowerPart(
    part: k::Term<TypedUtxoPart>, point: k::Term<Int>, scope: k::Term<List<TypedUtxoPart>>,
    rest: k::Term<LoweredEntries>,
) -> k::Term<LoweredEntries>;

#[k::function(total, internal)]
pub fn PartYields(part: k::Term<TypedUtxoPart>) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn ConstructorYields(body: k::Term<TypedBody>) -> k::Term<Int>;

k::equations! {
    for LowerParts;
    #[k::requires(index < list::size(parts))]
    next_part: (parts, index, point, scope) =>
        LowerPart(list::get(parts, index), point, scope,
            LowerParts(parts, index + 1, point + PartYields(list::get(parts, index)), scope));
    #[k::requires(index == list::size(parts))]
    all_parts: (_, _, _, _) => ResourceEntries::Entries(Entries::End(), Entries::End());
}

k::equations! {
    for PartYields;
    constructor_part: (UtxoPart::Constructor(_, _, body)) => ConstructorYields(body);
    other_part_public: (UtxoPart::PublicMethod(_)) => 0;
    other_part_abi: (UtxoPart::AbiImplementation(_, _)) => 0;
}

k::equations! {
    for ConstructorYields;
    count_yield: (Body::Yield(_, next)) => 1 + ConstructorYields(next);
    count_after_write: (Body::StorageWrite(_, _, next)) => ConstructorYields(next);
    count_tail: (Body::Tail(Expr::Unit())) => 0;
    count_return: (Body::Return(Expr::Unit())) => 0;
}

k::equations! {
    for LowerPart;
    constructor: (UtxoPart::Constructor(name, _, body), point, scope, ResourceEntries::Entries(ctors, methods)) =>
        ResourceEntries::Entries(Entries::Entry(name, LowerConstructor(body, point, scope), ctors), methods);
    public_method: (UtxoPart::PublicMethod(method), _, _, ResourceEntries::Entries(ctors, methods)) =>
        ResourceEntries::Entries(ctors, LowerMethod(method, methods));
    implemented_methods: (UtxoPart::AbiImplementation(_, functions), _, _, ResourceEntries::Entries(ctors, methods)) =>
        ResourceEntries::Entries(ctors, LowerMethods(functions, 0, methods));
}

#[k::function(partial, internal)]
pub fn LowerMethod(method: k::Term<TypedResourceMethod>, next: k::Term<Entrypoints>) -> k::Term<Entrypoints>;

#[k::function(partial, internal)]
pub fn LowerMethods(
    methods: k::Term<List<TypedResourceMethod>>, index: k::Term<Int>, next: k::Term<Entrypoints>,
) -> k::Term<Entrypoints>;

k::equations! {
    for LowerMethod;
    method_entry: (ResourceMethod::Method(name, _, result, body), next) =>
        Entries::Entry(name, LowerTypedBody(body, result), next);
}

k::equations! {
    for LowerMethods;
    #[k::requires(index < list::size(methods))]
    next_method: (methods, index, next) =>
        LowerMethod(list::get(methods, index), LowerMethods(methods, index + 1, next));
    #[k::requires(index == list::size(methods))]
    all_methods: (_, _, next) => next;
}

#[k::function(partial, internal)]
pub fn LowerConstructor(
    body: k::Term<TypedBody>, point: k::Term<Int>, scope: k::Term<List<TypedUtxoPart>>,
) -> k::Term<Code>;

k::equations! {
    for LowerConstructor;
    write_storage: (Body::StorageWrite(field, value, next), point, scope) =>
        Instruction::Store(field, LowerTypedExpression(value), LowerConstructor(next, point, scope));
    yield_to_caller: (Body::Yield(abis, next), point, scope) =>
        Instruction::Suspend(point, YieldMethods(scope, 0, abis), LowerConstructor(next, point + 1, scope));
    retire_at_end: (Body::Tail(Expr::Unit()), _, _) => Instruction::Retire();
    retire_on_return: (Body::Return(Expr::Unit()), _, _) => Instruction::Retire();
}

#[k::function(partial, internal)]
pub fn YieldMethods(
    parts: k::Term<List<TypedUtxoPart>>, index: k::Term<Int>, abis: k::Term<List<string::String>>,
) -> k::Term<Capabilities>;

#[k::function(partial, internal)]
pub fn AddYieldMethods(
    part: k::Term<TypedUtxoPart>, abis: k::Term<List<string::String>>, next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(partial, internal)]
pub fn AddMethodNames(
    methods: k::Term<List<TypedResourceMethod>>, index: k::Term<Int>, next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(total, internal)]
pub fn MethodName(method: k::Term<TypedResourceMethod>) -> k::Term<string::String>;

k::equations! {
    for YieldMethods;
    #[k::requires(index < list::size(parts))]
    next_part: (parts, index, abis) =>
        AddYieldMethods(list::get(parts, index), abis, YieldMethods(parts, index + 1, abis));
    #[k::requires(index == list::size(parts))]
    all_parts: (_, _, _) => Capability::End();
}

k::equations! {
    for AddYieldMethods;
    public_method: (UtxoPart::PublicMethod(method), _, next) => Capability::Method(MethodName(method), next);
    #[k::requires(list::contains(abi, abis))]
    yielded_abi: (UtxoPart::AbiImplementation(abi, methods), abis, next) => AddMethodNames(methods, 0, next);
    #[k::requires(!list::contains(abi, abis))]
    other_abi: (UtxoPart::AbiImplementation(abi, _), abis, next) => next;
    constructor: (UtxoPart::Constructor(_, _, _), _, next) => next;
}

k::equations! {
    for AddMethodNames;
    #[k::requires(index < list::size(methods))]
    next_name: (methods, index, next) =>
        Capability::Method(MethodName(list::get(methods, index)), AddMethodNames(methods, index + 1, next));
    #[k::requires(index == list::size(methods))]
    all_names: (_, _, next) => next;
}

k::equations! {
    for MethodName;
    typed_method_name: (ResourceMethod::Method(name, _, _, _)) => name;
}
