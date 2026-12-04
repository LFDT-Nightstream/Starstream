//! Resolve lexical identifier tokens to their textual names.

use k::builtin::{Id, string};
use starstream_syntax::{
    ContextualIdentifier, SourceIdentifier,
    origin::LocatedSourceIdentifier,
    test::TestKeyword,
    token::{BurnKeyword, IndexedKeyword, MintKeyword, TokenKeyword},
    utxo::MainKeyword,
};
use starstream_typed_ast::call::{Origin, SourceOrigin};

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn IdentifierTokenText(name: k::Term<Id>) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn IdentifierText(name: k::Term<SourceIdentifier>) -> k::Term<string::String>;

#[k::equation]
fn ordinary_identifier(
    name: Id,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    IdentifierTokenText(name)
}

#[k::equation]
fn contextual_main_identifier(
    name: MainKeyword,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    "main"
}

#[k::equation]
fn contextual_test_identifier(
    name: TestKeyword,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    "test"
}

k::equations! {
    for IdentifierText;
    located_identifier_text: (LocatedSourceIdentifier::At(name, _, _, _)) => IdentifierText(name);
    contextual_utxo: (ContextualIdentifier::UtxoIdentifier()) => "utxo";
    contextual_script: (ContextualIdentifier::ScriptIdentifier()) => "script";
    contextual_contract: (ContextualIdentifier::ContractIdentifier()) => "contract";
    contextual_event: (ContextualIdentifier::EventIdentifier()) => "event";
    contextual_effect: (ContextualIdentifier::EffectIdentifier()) => "effect";
    contextual_storage: (ContextualIdentifier::StorageIdentifier()) => "storage";
    contextual_impl: (ContextualIdentifier::ImplIdentifier()) => "impl";
    contextual_bool: (ContextualIdentifier::BoolIdentifier()) => "bool";
    contextual_i8: (ContextualIdentifier::I8Identifier()) => "i8";
    contextual_i16: (ContextualIdentifier::I16Identifier()) => "i16";
    contextual_i32: (ContextualIdentifier::I32Identifier()) => "i32";
    contextual_i64: (ContextualIdentifier::I64Identifier()) => "i64";
    contextual_u8: (ContextualIdentifier::U8Identifier()) => "u8";
    contextual_u16: (ContextualIdentifier::U16Identifier()) => "u16";
    contextual_u32: (ContextualIdentifier::U32Identifier()) => "u32";
    contextual_u64: (ContextualIdentifier::U64Identifier()) => "u64";
}

#[k::function(total, internal)]
pub fn IdentifierOrigin(name: k::Term<SourceIdentifier>) -> k::Term<SourceOrigin>;

k::equations! {
    for IdentifierOrigin;
    located_identifier_origin: (LocatedSourceIdentifier::At(_, module, start, end)) =>
        Origin::Span(module, start, end);
    #[k::equation(owise)]
    unlocated_identifier_origin: (_) => Origin::Unlocated();
}

#[k::equation]
fn contextual_token_identifier(
    name: TokenKeyword,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    "token"
}

#[k::equation]
fn contextual_mint_identifier(
    name: MintKeyword,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    "mint"
}

#[k::equation]
fn contextual_burn_identifier(
    name: BurnKeyword,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    "burn"
}

#[k::equation]
fn contextual_indexed_identifier(
    name: IndexedKeyword,
    k::term![IdentifierText(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    "indexed"
}
