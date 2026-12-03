//! Formats runtime execution results in the exact K concrete syntax of
//! `wasm-krs`'s `<results>` cell (`ResultList`).

use std::fmt::Write as _;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KResultItem {
    Core(KCoreVal),
    Comp(KCompVal),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KCoreVal {
    I32(u32),
    I64(u64),
    FuncRef(i64),
    ExternRef(i64),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KCompVal {
    Bool(bool),
    S8(i8),
    U8(u8),
    S16(i16),
    U16(u16),
    S32(i32),
    U32(u32),
    S64(i64),
    U64(u64),
    Char(u32),
    String(String),
    Record(Vec<(String, KCompVal)>),
    Variant(String, Option<Box<KCompVal>>),
    List(Vec<KCompVal>),
    Tuple(Vec<KCompVal>),
    Flags(Vec<String>),
    Enum(String),
    OptionNone,
    OptionSome(Box<KCompVal>),
    ResultOk(Option<Box<KCompVal>>),
    ResultErr(Option<Box<KCompVal>>),
}

pub fn format_result_list(items: &[KResultItem]) -> String {
    let mut out = ". ResultList".to_owned();
    for item in items.iter().rev() {
        out = format!("# rcons ( {} , {} )", format_result_item(item), out);
    }
    out
}

fn format_result_item(item: &KResultItem) -> String {
    match item {
        KResultItem::Core(v) => format!("# coreRes ( {} )", format_core_val(v)),
        KResultItem::Comp(v) => format!("# compRes ( {} )", format_comp_val(v)),
    }
}

fn format_core_val(v: &KCoreVal) -> String {
    match v {
        KCoreVal::I32(n) => format!("# i32 ( {n} )"),
        KCoreVal::I64(n) => format!("# i64 ( {n} )"),
        KCoreVal::FuncRef(addr) => format!("# funcref ( {addr} )"),
        KCoreVal::ExternRef(addr) => format!("# externref ( {addr} )"),
    }
}

fn format_comp_val(v: &KCompVal) -> String {
    match v {
        KCompVal::Bool(b) => format!("# cvBool ( {b} )"),
        KCompVal::S8(n) => format!("# cvS8 ( {n} )"),
        KCompVal::U8(n) => format!("# cvU8 ( {n} )"),
        KCompVal::S16(n) => format!("# cvS16 ( {n} )"),
        KCompVal::U16(n) => format!("# cvU16 ( {n} )"),
        KCompVal::S32(n) => format!("# cvS32 ( {n} )"),
        KCompVal::U32(n) => format!("# cvU32 ( {n} )"),
        KCompVal::S64(n) => format!("# cvS64 ( {n} )"),
        KCompVal::U64(n) => format!("# cvU64 ( {n} )"),
        KCompVal::Char(cp) => format!("# cvChar ( {cp} )"),
        KCompVal::String(s) => format!("# cvString ( b{} )", format_k_string(s)),
        KCompVal::Record(fields) => format!("# cvRecord ( {} )", format_field_list(fields)),
        KCompVal::Variant(case, payload) => format!(
            "# cvVariant ( {} , {} )",
            format_k_string(case),
            format_opt_comp_val(payload.as_deref())
        ),
        KCompVal::List(elems) => format!("# cvList ( {} )", format_comp_val_list(elems)),
        KCompVal::Tuple(elems) => format!("# cvTuple ( {} )", format_comp_val_list(elems)),
        KCompVal::Flags(names) => format!("# cvFlags ( {} )", format_str_list(names)),
        KCompVal::Enum(case) => format!("# cvEnum ( {} )", format_k_string(case)),
        KCompVal::OptionNone => "# cvOptionNone".to_owned(),
        KCompVal::OptionSome(inner) => format!("# cvOptionSome ( {} )", format_comp_val(inner)),
        KCompVal::ResultOk(inner) => {
            format!("# cvResultOk ( {} )", format_opt_comp_val(inner.as_deref()))
        }
        KCompVal::ResultErr(inner) => {
            format!(
                "# cvResultErr ( {} )",
                format_opt_comp_val(inner.as_deref())
            )
        }
    }
}

fn format_opt_comp_val(opt: Option<&KCompVal>) -> String {
    match opt {
        None => "# cvNone".to_owned(),
        Some(v) => format!("# cvSome ( {} )", format_comp_val(v)),
    }
}

fn format_comp_val_list(vals: &[KCompVal]) -> String {
    let mut out = ". CompValList".to_owned();
    for v in vals.iter().rev() {
        out = format!("# cvcons ( {} , {} )", format_comp_val(v), out);
    }
    out
}

fn format_field_list(fields: &[(String, KCompVal)]) -> String {
    let mut out = ". CompFieldValList".to_owned();
    for (name, val) in fields.iter().rev() {
        out = format!(
            "# cfcons ( # cfield ( {} , {} ) , {} )",
            format_k_string(name),
            format_comp_val(val),
            out
        );
    }
    out
}

fn format_str_list(strs: &[String]) -> String {
    let mut out = ". StrList".to_owned();
    for s in strs.iter().rev() {
        out = format!("# scons ( {} , {} )", format_k_string(s), out);
    }
    out
}

/// Format a UTF-8 Rust string as a K `String` literal whose bytes match
/// `bytes::BytesToString(utf8_bytes)` in `wasm-krs`.
fn format_k_string(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for &b in s.as_bytes() {
        match b {
            b'"' => out.push_str("\\\""),
            b'\\' => out.push_str("\\\\"),
            b'\n' => out.push_str("\\n"),
            b'\r' => out.push_str("\\r"),
            b'\t' => out.push_str("\\t"),
            0x20..=0x7E => out.push(b as char),
            _ => {
                let _ = write!(out, "\\x{b:02x}");
            }
        }
    }
    out.push('"');
    out
}
