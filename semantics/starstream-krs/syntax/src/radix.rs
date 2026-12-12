//! Radix integer token decoding helpers shared with downstream typecheck/interpret definitions.

use k::builtin::{Int, string};

#[k::function(partial, internal)]
pub fn ReadRadix(text: k::Term<string::String>) -> k::Term<Int> {
    ReadWithPrefix(string::substr(text, 0, 2), text)
}

#[k::function(partial, internal)]
pub fn ReadWithPrefix(
    prefix: k::Term<string::String>,
    text: k::Term<string::String>,
) -> k::Term<Int>;

#[k::function(partial, internal)]
pub fn ReadRadixDigits(
    digits: k::Term<string::String>,
    radix: k::Term<Int>,
    position: k::Term<Int>,
    value: k::Term<Int>,
) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn DigitValue(code: k::Term<Int>) -> k::Term<Int> {
    if code >= 97 {
        code - 97 + 10
    } else if code >= 65 {
        code - 65 + 10
    } else {
        code - 48
    }
}

k::equations! {
    for ReadWithPrefix;
    hexadecimal: ("0x", text) => ReadRadixDigits(text, 16, 2, 0);
    octal: ("0o", text) => ReadRadixDigits(text, 8, 2, 0);
    binary: ("0b", text) => ReadRadixDigits(text, 2, 2, 0);
}

k::equations! {
    for ReadRadixDigits;
    #[k::requires(position < string::length(digits))]
    accumulate_radix_digit: (digits, radix, position, value) =>
        ReadRadixDigits(digits, radix, position + 1,
            value * radix + DigitValue(string::ord(string::substr(digits, position, position + 1))));
    #[k::requires(position == string::length(digits))]
    radix_value: (digits, _, position, value) => value;
}
