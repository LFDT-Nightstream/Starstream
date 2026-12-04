//! Starstream quoted source tokens and their decoded string values.

use k::builtin::{Int, string};

#[k::token(regex = r#"[\"]([^\"\\]|\\[\"\\nrt])*[\"]"#)]
pub struct QuotedSource(pub String);

#[k::function(total, hook = "STRING.token2string")]
fn QuotedTokenText(token: k::Term<QuotedSource>) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn DecodeQuotedSource(token: k::Term<QuotedSource>) -> k::Term<string::String> {
    let raw = QuotedTokenText(token);
    DecodeCharacters(raw, 1, string::length(raw) - 1, "")
}

#[k::function(total)]
fn DecodeCharacters(
    text: k::Term<string::String>, index: k::Term<Int>, limit: k::Term<Int>, value: k::Term<string::String>,
) -> k::Term<string::String>;

#[k::function(total)]
fn DecodeCharacter(
    character: k::Term<string::String>, text: k::Term<string::String>, index: k::Term<Int>,
    limit: k::Term<Int>, value: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for DecodeCharacters;
    #[k::requires(index >= 0)]
    #[k::requires(index < limit)]
    #[k::requires(index <= index + 1)]
    #[k::requires(index + 1 <= string::length(text))]
    next: (text, index, limit, value) =>
        DecodeCharacter(string::substr(text, index, index + 1), text, index, limit, value);
    #[k::equation(owise)]
    end: (_, _, _, value) => value;
}

k::equations! {
    for DecodeCharacter;
    #[k::requires(character == string::chr(92))]
    #[k::requires(index >= 0)]
    #[k::requires(index + 1 < limit)]
    #[k::requires(index + 1 <= index + 2)]
    #[k::requires(index + 2 <= string::length(text))]
    escape: (character, text, index, limit, value) =>
        DecodeCharacters(text, index + 2, limit, string::concat(value,
            DecodeEscape(string::substr(text, index + 1, index + 2))));
    #[k::equation(owise)]
    plain: (character, text, index, limit, value) =>
        DecodeCharacters(text, index + 1, limit, string::concat(value, character));
}

#[k::function(total)]
fn DecodeEscape(character: k::Term<string::String>) -> k::Term<string::String>;

k::equations! {
    for DecodeEscape;
    line_feed: ("n") => string::chr(10);
    carriage_return: ("r") => string::chr(13);
    tab: ("t") => string::chr(9);
    // The remaining scanner-admitted escapes quote a backslash or a quote.
    #[k::equation(owise)]
    unchanged: (character) => character;
}
