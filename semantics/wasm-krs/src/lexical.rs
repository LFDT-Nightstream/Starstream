//! WebAssembly Text Format (WAT) lexical grammar: layout, named regex fragments,
//! and closed token sorts shared by Core Wasm and the Component Model.
//!
//! Layout follows WAT §6.2 (whitespace, `;;` line comments, and `(; ... ;)` block
//! comments; block comments are non-nested because K `#Layout` is regex-based).
//! Numeric tokens are split into disjoint closed sorts (`NatLit`, `SignedIntLit`,
//! `FloatLit`) and unified through open sorts (`IntVal`, `FloatVal`, `Index`) to
//! avoid scanner ambiguity while matching WAT §6.3.

use k::{KItem, KResult};

k::lexical! {
    /// Decimal digit.
    Digit = r"[0-9]";
    /// Hexadecimal digit.
    HexDigit = r"[0-9a-fA-F]";
    /// Non-zero hexadecimal digit.
    NzHex = r"[1-9a-fA-F]";
    /// Unsigned decimal integer with optional `_` separators.
    Num = r"{Digit}(_?{Digit})*";
    /// Unsigned hexadecimal integer with optional `_` separators.
    HexNum = r"{HexDigit}(_?{HexDigit})*";
    /// Hexadecimal Unicode scalar value (`0 <= cp <= 0x10FFFF`, excluding
    /// UTF-16 surrogates `0xD800..=0xDFFF`) with optional `_` separators and
    /// leading zeros (WAT §6.3.3).
    UnicodeScalarHex = r"(0(_?0)*|(0_?)*({NzHex}|({NzHex}_?{HexDigit})|({NzHex}_?{HexDigit}_?{HexDigit})|([1-9a-cA-Ce-fE-F]_?{HexDigit}_?{HexDigit}_?{HexDigit})|([dD]_?[0-7]_?{HexDigit}_?{HexDigit})|({NzHex}_?{HexDigit}_?{HexDigit}_?{HexDigit}_?{HexDigit})|(1_?0_?{HexDigit}_?{HexDigit}_?{HexDigit}_?{HexDigit})))";
    /// Explicit numeric sign.
    Sign = r"[+\-]";
    /// Decimal exponent.
    Exp = r"[eE]{Sign}?{Num}";
    /// Binary exponent for hexadecimal floats.
    HexExp = r"[pP]{Sign}?{Num}";
    /// WAT identifier character (`idchar`, Wasm spec §6.3.5), excluding `:` so
    /// K configuration variables like `$PGM:WasmDocument` in generated
    /// `definition.k` are not swallowed by longest-match lexing in K's
    /// rule/configuration scanner (so Component Model `:`-bearing `$id`s are
    /// intentionally not matched here).
    IdChar = r"[0-9A-Za-z!#$%&'*+\-./<=>?@\\\^_`|~]";
    /// Single character or escape sequence inside a WAT byte string.
    StringElem = r#"([^\"\\\n\r\t]|\\[tnr'\"\\]|\\{HexDigit}{HexDigit}|\\u\{{UnicodeScalarHex}\})"#;
}

k::layout! {
    r"(;;[^\n\r]*)",
    r"(\(;([^;]|;+[^;)])*;+\))",
    r"([\ \n\r\t])",
}

k::sorts! {
    // Non-empty space-separated sequence of WAT indices.
    Indices: KResult;
    // Non-empty space-separated sequence of WAT byte strings.
    WasmStrings: KResult;
    // An unsigned or signed WAT integer literal (`i32.const`, `i64.const`).
    IntVal: KResult;
    // A WAT floating-point literal, including integer-shaped floats (`f32.const`, `f64.const`).
    FloatVal: KResult;
    // A WAT index: either a numeric index (`NatLit`) or a symbolic `$id` (`WasmId`).
    Index: Indices;

    impl KItem for WasmId, NatLit, SignedIntLit, FloatLit, WasmString;
    impl KResult for WasmId, NatLit, SignedIntLit, FloatLit, WasmString;
    impl IntVal for NatLit, SignedIntLit;
    impl FloatVal for NatLit, SignedIntLit, FloatLit;
    impl Index for NatLit, WasmId;
    impl WasmStrings for WasmString;
}

/// A symbolic WAT identifier starting with `$` (e.g. `$main`, `$0`).
#[k::token(regex = r"\${IdChar}+")]
pub struct WasmId(pub String);

/// An unsigned decimal or hexadecimal WAT integer literal (`42`, `1_000`, `0x1f`).
#[k::token(regex = r"{Num}")]
#[k::token(regex = r"0x{HexNum}")]
pub struct NatLit(pub String);

/// An explicitly signed decimal or hexadecimal WAT integer literal (`+1`, `-42`, `-0xff`).
#[k::token(regex = r"{Sign}{Num}")]
#[k::token(regex = r"{Sign}0x{HexNum}")]
pub struct SignedIntLit(pub String);

/// A WAT floating-point literal with decimal/hex fraction, exponent, `inf`, or `nan`.
#[k::token(regex = r"{Sign}?{Num}\.{Num}?{Exp}?")]
#[k::token(regex = r"{Sign}?{Num}{Exp}")]
#[k::token(regex = r"{Sign}?0x{HexNum}\.{HexNum}?{HexExp}?")]
#[k::token(regex = r"{Sign}?0x{HexNum}{HexExp}")]
#[k::token(regex = r"{Sign}?inf")]
#[k::token(regex = r"{Sign}?nan")]
#[k::token(regex = r"{Sign}?nan:0x{HexNum}")]
pub struct FloatLit(pub String);

/// A quoted WAT byte string literal (`"memory"`, `"\04\00"`).
#[k::token(regex = r#"\"{StringElem}*\""#)]
pub struct WasmString(pub String);

/// Non-empty space-separated sequence of WAT indices (`Index+`).
#[k::constructors(sort = Indices, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum IndicesSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: Index, tail: Indices },
}

/// Non-empty space-separated sequence of WAT byte strings (`WasmString+`).
#[k::constructors(sort = WasmStrings, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum WasmStringsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: WasmString, tail: WasmStrings },
}
