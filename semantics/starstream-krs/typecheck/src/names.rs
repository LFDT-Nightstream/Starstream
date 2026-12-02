//! Resolve lexical identifier tokens to their textual names.

use k::builtin::{Id, string};
use starstream_syntax::{SourceIdentifier, utxo::MainKeyword};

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
