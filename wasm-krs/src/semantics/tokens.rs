//! Decoding WAT lexical tokens (`NatLit`, `SignedIntLit`, `IntVal`, `WasmId`,
//! `WasmString`) into K builtin `Int`, `String`, and `Bytes` values.

use k::Term;
use k::builtin::{Bytes, Int, bytes, int, string};

use crate::lexical::{IntVal, NatLit, SignedIntLit, WasmId, WasmString};

/// Native K `STRING.token2string` hooks for each closed WAT token sort.
#[k::function(total, internal, hook = "STRING.token2string")]
pub fn NatToRawString(tok: Term<NatLit>) -> Term<string::String>;

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn SignedToRawString(tok: Term<SignedIntLit>) -> Term<string::String>;

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn IdToString(tok: Term<WasmId>) -> Term<string::String>;

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn WasmStrToRawString(tok: Term<WasmString>) -> Term<string::String>;

/// Native K `STRING.replaceAll` hook (used to strip `_` digit separators).
#[k::function(total, internal, hook = "STRING.replaceAll")]
pub fn StrReplaceAll(
    haystack: Term<string::String>,
    needle: Term<string::String>,
    replacement: Term<string::String>,
) -> Term<string::String>;

/// Native K `STRING.string2base` hook (used for hexadecimal literals & escapes).
#[k::function(total, internal, hook = "STRING.string2base")]
pub fn StrToBase(text: Term<string::String>, base: Term<Int>) -> Term<Int>;

/// Decode an unsigned decimal or `0x`-prefixed hexadecimal numeric string (with
/// optional `_` separators) into an `Int`.
#[k::function(
    total,
    assumed = "only applied to valid WAT NatLit/SignedIntLit text",
    internal
)]
pub fn DecodeUnsignedStr(raw: Term<string::String>) -> Term<Int> {
    DecodeUnsignedClean(StrReplaceAll(raw, "_", ""))
}

#[k::function(
    total,
    assumed = "only applied to cleaned WAT unsigned numeric text",
    internal
)]
pub fn DecodeUnsignedClean(clean: Term<string::String>) -> Term<Int> {
    if string::length(clean) >= 2 {
        if string::substr(clean, 0, 2) == "0x" {
            StrToBase(string::substr(clean, 2, string::length(clean)), 16)
        } else {
            string::to_int(clean)
        }
    } else {
        string::to_int(clean)
    }
}

/// Decode a `NatLit` token into a non-negative `Int`.
#[k::function(
    total,
    assumed = "NatLit tokens always satisfy the WAT unsigned int regex",
    internal
)]
pub fn DecodeNat(tok: Term<NatLit>) -> Term<Int> {
    DecodeUnsignedStr(NatToRawString(tok))
}

/// Decode a `SignedIntLit` token (`+...` or `-...`, decimal or hex) into an `Int`.
#[k::function(
    total,
    assumed = "SignedIntLit tokens always start with '+' or '-'",
    internal
)]
pub fn DecodeSigned(tok: Term<SignedIntLit>) -> Term<Int> {
    DecodeSignedStr(SignedToRawString(tok))
}

#[k::function(total, assumed = "only applied to valid SignedIntLit text", internal)]
pub fn DecodeSignedStr(raw: Term<string::String>) -> Term<Int> {
    if string::substr(raw, 0, 1) == "-" {
        -DecodeUnsignedStr(string::substr(raw, 1, string::length(raw)))
    } else if string::substr(raw, 0, 1) == "+" {
        DecodeUnsignedStr(string::substr(raw, 1, string::length(raw)))
    } else {
        DecodeUnsignedStr(raw)
    }
}

/// Decode an open `IntVal` (`NatLit` or `SignedIntLit`) into an `Int`.
#[k::function(
    total,
    assumed = "IntVal inhabitants are NatLit or SignedIntLit",
    internal
)]
pub fn DecodeIntVal(val: Term<IntVal>) -> Term<Int>;

#[k::equation]
fn decode_intval_nat(v: Term<NatLit>, k::term![DecodeIntVal(v)]: Term<Int>) -> Term<Int> {
    DecodeNat(v)
}

#[k::equation]
fn decode_intval_signed(v: Term<SignedIntLit>, k::term![DecodeIntVal(v)]: Term<Int>) -> Term<Int> {
    DecodeSigned(v)
}

#[k::equation(owise)]
fn decode_intval_other(v: Term<IntVal>, k::term![DecodeIntVal(v)]: Term<Int>) -> Term<Int> {
    0
}

/// Encode a Unicode scalar codepoint (`0 <= cp <= 0x10FFFF`) into its UTF-8 `Bytes`.
#[k::function(total, assumed = "cp is a valid non-negative Unicode scalar", internal)]
pub fn EncodeUtf8Codepoint(cp: Term<Int>) -> Term<Bytes> {
    if cp < 0x80 {
        bytes::pad_right(bytes::empty(), 1, cp)
    } else if cp < 0x800 {
        bytes::concat(
            bytes::pad_right(bytes::empty(), 1, 0xC0 + int::div_euclid(cp, 64)),
            bytes::pad_right(bytes::empty(), 1, 0x80 + int::rem_euclid(cp, 64)),
        )
    } else if cp < 0x10000 {
        bytes::concat(
            bytes::pad_right(bytes::empty(), 1, 0xE0 + int::div_euclid(cp, 4096)),
            bytes::concat(
                bytes::pad_right(
                    bytes::empty(),
                    1,
                    0x80 + int::rem_euclid(int::div_euclid(cp, 64), 64),
                ),
                bytes::pad_right(bytes::empty(), 1, 0x80 + int::rem_euclid(cp, 64)),
            ),
        )
    } else {
        bytes::concat(
            bytes::pad_right(bytes::empty(), 1, 0xF0 + int::div_euclid(cp, 262144)),
            bytes::concat(
                bytes::pad_right(
                    bytes::empty(),
                    1,
                    0x80 + int::rem_euclid(int::div_euclid(cp, 4096), 64),
                ),
                bytes::concat(
                    bytes::pad_right(
                        bytes::empty(),
                        1,
                        0x80 + int::rem_euclid(int::div_euclid(cp, 64), 64),
                    ),
                    bytes::pad_right(bytes::empty(), 1, 0x80 + int::rem_euclid(cp, 64)),
                ),
            ),
        )
    }
}

/// Decode a WAT string body (with surrounding quotes already stripped) into raw `Bytes`.
#[k::function(
    total,
    assumed = "terminates because idx strictly increases toward len",
    internal
)]
pub fn DecodeWasmStrLoop(
    raw: Term<string::String>,
    idx: Term<Int>,
    len: Term<Int>,
    acc: Term<Bytes>,
) -> Term<Bytes> {
    if idx >= len {
        acc
    } else if string::ord(string::substr(raw, idx, idx + 1)) == 92 {
        DecodeWasmStrEscape(raw, idx + 1, len, acc)
    } else {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::StringToBytes(string::substr(raw, idx, idx + 1))),
        )
    }
}

#[k::function(
    total,
    assumed = "terminates because idx strictly increases toward len",
    internal
)]
pub fn DecodeWasmStrEscape(
    raw: Term<string::String>,
    idx: Term<Int>,
    len: Term<Int>,
    acc: Term<Bytes>,
) -> Term<Bytes> {
    if idx >= len {
        acc
    } else if string::substr(raw, idx, idx + 1) == "t" {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::pad_right(bytes::empty(), 1, 9)),
        )
    } else if string::substr(raw, idx, idx + 1) == "n" {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::pad_right(bytes::empty(), 1, 10)),
        )
    } else if string::substr(raw, idx, idx + 1) == "r" {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::pad_right(bytes::empty(), 1, 13)),
        )
    } else if string::ord(string::substr(raw, idx, idx + 1)) == 34 {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::pad_right(bytes::empty(), 1, 34)),
        )
    } else if string::substr(raw, idx, idx + 1) == "'" {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::pad_right(bytes::empty(), 1, 39)),
        )
    } else if string::ord(string::substr(raw, idx, idx + 1)) == 92 {
        DecodeWasmStrLoop(
            raw,
            idx + 1,
            len,
            bytes::concat(acc, bytes::pad_right(bytes::empty(), 1, 92)),
        )
    } else if string::substr(raw, idx, idx + 1) == "u" {
        DecodeWasmStrUnicode(raw, idx + 2, len, acc)
    } else if idx + 2 <= len {
        DecodeWasmStrLoop(
            raw,
            idx + 2,
            len,
            bytes::concat(
                acc,
                bytes::pad_right(
                    bytes::empty(),
                    1,
                    StrToBase(string::substr(raw, idx, idx + 2), 16),
                ),
            ),
        )
    } else {
        acc
    }
}

#[k::function(
    total,
    assumed = "terminates on closing '}' of \\u{...} escape",
    internal
)]
pub fn DecodeWasmStrUnicode(
    raw: Term<string::String>,
    start: Term<Int>,
    len: Term<Int>,
    acc: Term<Bytes>,
) -> Term<Bytes> {
    DecodeWasmStrUnicodeAt(raw, start, string::find(raw, "}", start), len, acc)
}

#[k::function(total, assumed = "terminates because end >= start", internal)]
pub fn DecodeWasmStrUnicodeAt(
    raw: Term<string::String>,
    start: Term<Int>,
    end: Term<Int>,
    len: Term<Int>,
    acc: Term<Bytes>,
) -> Term<Bytes> {
    if end < start {
        acc
    } else {
        DecodeWasmStrLoop(
            raw,
            end + 1,
            len,
            bytes::concat(
                acc,
                EncodeUtf8Codepoint(StrToBase(
                    StrReplaceAll(string::substr(raw, start, end), "_", ""),
                    16,
                )),
            ),
        )
    }
}

/// Decode a `WasmString` token into raw `Bytes` (handling all WAT byte & Unicode escapes).
#[k::function(
    total,
    assumed = "WasmString tokens are surrounded by double quotes",
    internal
)]
pub fn DecodeWasmBytes(tok: Term<WasmString>) -> Term<Bytes> {
    DecodeWasmBytesRaw(WasmStrToRawString(tok))
}

#[k::function(total, assumed = "raw WasmString text has length >= 2", internal)]
pub fn DecodeWasmBytesRaw(raw: Term<string::String>) -> Term<Bytes> {
    if string::length(raw) < 2 {
        bytes::empty()
    } else {
        DecodeWasmStrLoop(raw, 1, string::length(raw) - 1, bytes::empty())
    }
}

/// Decode a `WasmString` token as a UTF-8 K `String` (for export/import/field names).
#[k::function(total, assumed = "name strings in WAT are valid UTF-8", internal)]
pub fn DecodeWasmString(tok: Term<WasmString>) -> Term<string::String> {
    bytes::BytesToString(DecodeWasmBytes(tok))
}

/// Decode a single-character UTF-8 `WasmString` token (as in `(char.const "A")`)
/// into its Unicode scalar codepoint `Int`.
#[k::function(
    total,
    assumed = "char.const string contains a valid 1-scalar UTF-8 sequence",
    internal
)]
pub fn DecodeWasmChar(tok: Term<WasmString>) -> Term<Int> {
    DecodeUtf8FirstCodepoint(DecodeWasmBytes(tok))
}

#[k::function(
    total,
    assumed = "valid non-empty UTF-8 byte sequence for one char",
    internal
)]
pub fn DecodeUtf8FirstCodepoint(bs: Term<Bytes>) -> Term<Int> {
    if bytes::length(bs) == 0 {
        0
    } else if bytes::get(bs, 0) < 0x80 {
        bytes::get(bs, 0)
    } else if bytes::get(bs, 0) < 0xE0 {
        if bytes::length(bs) >= 2 {
            (bytes::get(bs, 0) - 0xC0) * 64 + (bytes::get(bs, 1) - 0x80)
        } else {
            0
        }
    } else if bytes::get(bs, 0) < 0xF0 {
        if bytes::length(bs) >= 3 {
            (bytes::get(bs, 0) - 0xE0) * 4096
                + (bytes::get(bs, 1) - 0x80) * 64
                + (bytes::get(bs, 2) - 0x80)
        } else {
            0
        }
    } else if bytes::length(bs) >= 4 {
        (bytes::get(bs, 0) - 0xF0) * 262144
            + (bytes::get(bs, 1) - 0x80) * 4096
            + (bytes::get(bs, 2) - 0x80) * 64
            + (bytes::get(bs, 3) - 0x80)
    } else {
        0
    }
}
