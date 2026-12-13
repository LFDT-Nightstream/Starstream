//! Index checked token declarations and their executable members.

use crate::image::{LinkedDeclaration, LinkedEntry, Storage, StorageFields};
use crate::lower::LowerTypedBody;
use k::builtin::{Int, List, Map, list, map, string};
use starstream_typed_ast::call::{DeclId, DeclKind, DeclarationId, DeclarationKind};
use starstream_typed_ast::token::{
    Field, Kind, Member, TokenAction, TokenOperation, TypedTokenField, TypedTokenMember,
};
use starstream_typed_ast::{CheckedResult, TypedBody, TypedParameter};

#[k::function(partial, internal)]
pub fn IndexToken(
    module: k::Term<string::String>,
    name: k::Term<string::String>,
    fields: k::Term<List<TypedTokenField>>,
    members: k::Term<List<TypedTokenMember>>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>> {
    IndexTokenMembers(
        module,
        name,
        members,
        0,
        map::update(
            table,
            DeclId::Declared(module, DeclKind::Token(), name),
            LinkedEntry::Token(LowerTokenFields(fields, 0), LowerCallbacks(members, 0)),
        ),
    )
}

#[k::function(partial, internal)]
pub fn LowerTokenFields(
    fields: k::Term<List<TypedTokenField>>,
    index: k::Term<Int>,
) -> k::Term<StorageFields>;

#[k::function(partial, internal)]
pub fn LowerTokenField(
    field: k::Term<TypedTokenField>,
    rest: k::Term<StorageFields>,
) -> k::Term<StorageFields>;

k::equations! {
    for LowerTokenFields;
    #[k::requires(index < list::size(fields))]
    lower_next_token_field: (fields, index) =>
        LowerTokenField(list::get(fields, index), LowerTokenFields(fields, index + 1));
    #[k::requires(index == list::size(fields))]
    all_token_fields: (fields, index) => Storage::End();
}

k::equations! {
    for LowerTokenField;
    token_field_layout: (Field::Field(name, ty, _), rest) => Storage::TypedField(name, ty, rest);
}

#[k::function(partial, internal)]
pub fn LowerCallbacks(
    members: k::Term<List<TypedTokenMember>>,
    index: k::Term<Int>,
) -> k::Term<Map<TokenOperation, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn AddCallback(
    member: k::Term<TypedTokenMember>,
    rest: k::Term<Map<TokenOperation, LinkedDeclaration>>,
) -> k::Term<Map<TokenOperation, LinkedDeclaration>>;

k::equations! {
    for LowerCallbacks;
    #[k::requires(index < list::size(members))]
    next_callback: (members, index) => AddCallback(list::get(members, index), LowerCallbacks(members, index + 1));
    #[k::requires(index == list::size(members))]
    all_callbacks: (members, index) => map::empty();
}

k::equations! {
    for AddCallback;
    attach_callback: (Member::Member(Kind::Attach(), _, parameters, result, body), rest) =>
        map::update(rest, TokenAction::Attach(), LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
    detach_callback: (Member::Member(Kind::Detach(), _, parameters, result, body), rest) =>
        map::update(rest, TokenAction::Detach(), LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
    #[k::equation(owise)]
    other_token_member: (_, rest) => rest;
}

#[k::function(partial, internal)]
pub fn IndexTokenMembers(
    module: k::Term<string::String>,
    token: k::Term<string::String>,
    members: k::Term<List<TypedTokenMember>>,
    index: k::Term<Int>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexTokenMember(
    module: k::Term<string::String>,
    token: k::Term<string::String>,
    member: k::Term<TypedTokenMember>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial)]
fn IndexTokenLocalMember(
    owner: k::Term<DeclarationId>,
    index: k::Term<Int>,
    member: k::Term<TypedTokenMember>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>>;

#[k::function(partial, internal)]
pub fn IndexTokenEntry(
    module: k::Term<string::String>,
    token: k::Term<string::String>,
    kind: k::Term<DeclarationKind>,
    member: k::Term<string::String>,
    parameters: k::Term<List<TypedParameter>>,
    result: k::Term<CheckedResult>,
    body: k::Term<TypedBody>,
    table: k::Term<Map<DeclarationId, LinkedDeclaration>>,
) -> k::Term<Map<DeclarationId, LinkedDeclaration>> {
    map::update(
        table,
        DeclId::Declared(
            module,
            kind,
            string::concat(token, string::concat("::", member)),
        ),
        LinkedEntry::TokenMember(
            DeclId::Declared(module, DeclKind::Token(), token),
            parameters,
            LowerTypedBody(body, result),
        ),
    )
}

k::equations! {
    for IndexTokenMembers;
    #[k::requires(index < list::size(members))]
    index_next_token_member: (module, token, members, index, table) =>
        IndexTokenMembers(module, token, members, index + 1,
            IndexTokenMember(module, token, list::get(members, index),
                IndexTokenLocalMember(DeclId::Declared(module, DeclKind::Token(), token), index,
                    list::get(members, index), table)));
    #[k::requires(index == list::size(members))]
    indexed_token_members: (_, _, members, index, table) => table;
}

k::equations! {
    for IndexTokenLocalMember;
    token_local_body: (owner, index, Member::Member(_, _, parameters, result, body), table) =>
        map::update(table, DeclId::TokenMember(owner, index), LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
}

k::equations! {
    for IndexTokenMember;
    mint_member: (module, token, Member::Member(Kind::Mint(), member, parameters, result, body), table) =>
        IndexTokenEntry(module, token, DeclKind::TokenMint(), member, parameters, result, body, table);
    burn_member: (module, token, Member::Member(Kind::Burn(), member, parameters, result, body), table) =>
        IndexTokenEntry(module, token, DeclKind::TokenBurn(), member, parameters, result, body, table);
    token_helper: (module, token, Member::Member(Kind::Helper(), member, parameters, result, body), table) =>
        map::update(table, DeclId::Declared(module, DeclKind::Helper(), string::concat(token, string::concat("::", member))),
            LinkedEntry::Code(parameters, LowerTypedBody(body, result)));
    #[k::equation(owise)]
    indexed_callback_elsewhere: (_, _, _, table) => table;
}
