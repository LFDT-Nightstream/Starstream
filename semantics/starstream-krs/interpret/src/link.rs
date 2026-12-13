//! Index executable declarations by the identities assigned by the checker.

use crate::image::{Entries, Entrypoints, Image, Key, LinkedDeclaration, LinkedEntry, Program};
use crate::lower::{LowerTypedBody, RuntimeResult};
use crate::lower_token::IndexToken;
use crate::lower_utxo::LowerResource;
use k::builtin::{Int, List, Map, list, map, string};
use starstream_typed_ast::call::{DeclId, DeclKind, DeclarationId, DeclarationKind};
use starstream_typed_ast::module_graph::{Module, TypedModule};
use starstream_typed_ast::utxo::{ResourceMethod, TypedResourceMethod, TypedUtxoPart, UtxoPart};
use starstream_typed_ast::{Definition, Program as TypedProgram, ResultType, TypedDefinition};

#[k::function(partial, internal)]
pub fn IndexModules(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexModule(
    module: k::Term<TypedModule>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexDefinitions(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    test_index: k::Term<Int>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexNextDefinition(
    module: k::Term<string::String>,
    definition: k::Term<TypedDefinition>,
    definitions: k::Term<List<TypedDefinition>>,
    next: k::Term<Int>,
    test_index: k::Term<Int>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexDefinition(
    module: k::Term<string::String>,
    definition: k::Term<TypedDefinition>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexResource(
    module: k::Term<string::String>,
    abis: k::Term<List<DeclarationId>>,
    image: k::Term<Program>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexMembers(
    resource: k::Term<DeclarationId>,
    kind: k::Term<DeclarationKind>,
    members: k::Term<Entrypoints>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

k::equations! {
    for IndexModules;
    #[k::requires(index == list::size(modules))]
    done_indexing: (modules, index, table) => table;
    #[k::requires(index < list::size(modules))]
    next_module: (modules, index, table) => IndexModules(modules, index + 1, IndexModule(list::get(modules, index), table));
}

k::equations! {
    for IndexModule;
    simple_module: (Module::Module(id, TypedProgram::Definitions(definitions), _), table) =>
        IndexDefinitions(id, definitions, 0, 0, table);
    resolved_module: (Module::Linked(id, TypedProgram::Definitions(definitions), _, _), table) =>
        IndexDefinitions(id, definitions, 0, 0, table);
    wasm_has_no_guest_bodies: (Module::Wasm(_, _), table) => table;
}

k::equations! {
    for IndexDefinitions;
    #[k::requires(index == list::size(definitions))]
    done_definitions: (_, definitions, index, _, table) => table;
    #[k::requires(index < list::size(definitions))]
    next_definition: (module, definitions, index, test_index, table) =>
        IndexNextDefinition(module, list::get(definitions, index), definitions, index + 1, test_index, table);
}

k::equations! {
    for IndexNextDefinition;
    index_test: (module, Definition::Test(_, body), definitions, next, test_index, table) =>
        IndexDefinitions(module, definitions, next, test_index + 1,
            map::update(table, DeclId::EmbeddedTest(module, test_index),
                LinkedEntry::Code([], LowerTypedBody(body, ResultType::Unit()))));
    #[k::equation(owise)]
    index_definition: (module, definition, definitions, next, test_index, table) =>
        IndexDefinitions(module, definitions, next, test_index, IndexDefinition(module, definition, table));
}

k::equations! {
    for IndexDefinition;
    index_coordinator: (module, Definition::Script(name, parameters, result, body), table) =>
        map::update(table, DeclId::Declared(module, DeclKind::Coordinator(), name), LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
    index_helper: (module, Definition::Helper(name, parameters, result, body), table) =>
        map::update(table, DeclId::Declared(module, DeclKind::Helper(), name), LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
    index_interface: (module, Definition::Abi(name, methods), table) =>
        map::update(table, DeclId::Declared(module, DeclKind::Abi(), name), LinkedEntry::Interface(methods));
    index_resource: (module, Definition::Utxo(name, fields, parts), table) =>
        IndexResource(module, Implementations(parts), LowerResource(Definition::Utxo(name, fields, parts), Image::End()),
            IndexUtxoParts(parts, 0, DeclId::Declared(module, DeclKind::Utxo(), name), table));
    index_token: (module, Definition::Token(name, fields, members), table) =>
        IndexToken(module, name, fields, members, table);
    #[k::equation(owise)]
    non_executable: (_, _, table) => table;
}

#[k::function(partial)]
fn Implementations(parts: k::Term<List<TypedUtxoPart>>) -> k::Term<List<DeclarationId>>;

k::equations! {
    for Implementations;
    no_parts: [] => [];
    include_abi: [UtxoPart::AbiImplementation(abi, _, _), rest @ ..] =>
        list::concat(list::item(abi), Implementations(rest));
    #[k::equation(owise)]
    omit_non_abi: [_, rest @ ..] => Implementations(rest);
}

k::equations! {
    for IndexResource;
    index_resource_members: (module, abis, Image::Resource(name, fields, constructors, methods, _), table) =>
        IndexMembers(DeclId::Declared(module, DeclKind::Utxo(), name), DeclKind::Method(), methods,
            IndexMembers(DeclId::Declared(module, DeclKind::Utxo(), name), DeclKind::Constructor(), constructors,
                map::update(table, DeclId::Declared(module, DeclKind::Utxo(), name), LinkedEntry::Resource(fields, constructors, abis))));
}

k::equations! {
    for IndexMembers;
    all_members: (_, _, Entries::End(), table) => table;
    add_member: (DeclId::Declared(module, DeclKind::Utxo(), name), kind, Entries::Member(member, parameters, result, body, rest), table) =>
        IndexMembers(DeclId::Declared(module, DeclKind::Utxo(), name), kind, rest,
            map::update(table, DeclId::Declared(module, kind, string::concat(name, string::concat("::", member))),
                LinkedEntry::Member(DeclId::Declared(module, DeclKind::Utxo(), name), Key::Public(member), parameters, result, body)));
}

#[k::function(partial)]
fn IndexUtxoParts(
    parts: k::Term<List<TypedUtxoPart>>,
    index: k::Term<Int>,
    owner: k::Term<DeclarationId>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial)]
fn IndexUtxoPart(
    part: k::Term<TypedUtxoPart>,
    owner: k::Term<DeclarationId>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial)]
fn IndexAbiMethods(
    methods: k::Term<List<TypedResourceMethod>>,
    index: k::Term<Int>,
    owner: k::Term<DeclarationId>,
    abi: k::Term<DeclarationId>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial)]
fn IndexAbiMethod(
    method: k::Term<TypedResourceMethod>,
    owner: k::Term<DeclarationId>,
    abi: k::Term<DeclarationId>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

k::equations! {
    for IndexUtxoParts;
    #[k::requires(index < list::size(parts))]
    next_resource_part: (parts, index, owner, table) =>
        IndexUtxoParts(parts, index + 1, owner, IndexUtxoPart(list::get(parts, index), owner, table));
    #[k::requires(index == list::size(parts))]
    all_resource_parts: (parts, index, _, table) => table;
}

k::equations! {
    for IndexUtxoPart;
    index_private_method_body: (UtxoPart::PrivateMethod(declaration, ResourceMethod::Method(_, parameters, result, body)), _, table) =>
        map::update(table, declaration, LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
    index_abi_implementation: (UtxoPart::AbiImplementation(abi, methods, _), owner, table) =>
        IndexAbiMethods(methods, 0, owner, abi, table);
    #[k::equation(owise)]
    other_utxo_member: (_, _, table) => table;
}

k::equations! {
    for IndexAbiMethods;
    #[k::requires(index < list::size(methods))]
    next_abi_method: (methods, index, owner, abi, table) =>
        IndexAbiMethods(methods, index + 1, owner, abi, IndexAbiMethod(list::get(methods, index), owner, abi, table));
    #[k::requires(index == list::size(methods))]
    all_abi_methods: (methods, index, _, _, table) => table;
}

k::equations! {
    for IndexAbiMethod;
    index_nominal_abi_method: (ResourceMethod::Method(name, parameters, result, body), owner, abi, table) =>
        LinkAbiMember(owner, abi, name,
            LinkedEntry::Member(owner, Key::Qualified(abi, name), parameters, RuntimeResult(result), LowerTypedBody(body, result)), table);
}

// Older host requests carry only Owner::name. Preserve this alias only
// when it identifies one implementation. Public members are indexed last.
#[k::function(partial)]
fn LinkAbiMember(
    owner: k::Term<DeclarationId>,
    abi: k::Term<DeclarationId>,
    name: k::Term<string::String>,
    member: k::Term<LinkedDeclaration>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

k::equations! {
    for LinkAbiMember;
    qualified_and_short: (owner @ DeclId::Declared(module, DeclKind::Utxo(), resource), abi, name, member, table) =>
        map::update(LinkShortName(DeclId::Declared(module, DeclKind::Method(),
            string::concat(resource, string::concat("::", name))), member, table),
            DeclId::UtxoAbiMethod(owner, abi, name), member);
}

#[k::function(partial)]
fn LinkShortName(
    alias: k::Term<DeclarationId>,
    member: k::Term<LinkedDeclaration>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>> {
    if map::in_keys(alias, table) {
        map::update(table, alias, LinkedEntry::Ambiguous())
    } else {
        map::update(table, alias, member)
    }
}
