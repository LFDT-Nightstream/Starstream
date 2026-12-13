//! Formats runtime execution results in the exact KRS typed JSON value
//! representation of `wasm-krs`'s `<results>` cell (`ResultList`).

use std::fmt::Write as _;

use serde_json::{Value, json};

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

pub fn format_result_list(items: &[KResultItem]) -> Value {
    let mut out = Value::String("Nil".to_owned());
    for item in items.iter().rev() {
        out = json!({
            "Cons": {
                "head": format_result_item(item),
                "tail": out,
            }
        });
    }
    out
}

fn format_result_item(item: &KResultItem) -> Value {
    match item {
        KResultItem::Core(v) => json!({ "CoreRes": { "val": format_core_val(v) } }),
        KResultItem::Comp(v) => json!({ "CompRes": { "val": format_comp_val(v) } }),
    }
}

fn format_u64(n: u64) -> Value {
    match i64::try_from(n) {
        Ok(small) => json!(small),
        Err(_) => json!({ "$int": n.to_string() }),
    }
}

fn format_hex_bytes(bytes: &[u8]) -> Value {
    let mut hex = String::with_capacity(bytes.len() * 2);
    for &b in bytes {
        let _ = write!(hex, "{b:02x}");
    }
    json!({ "$hex": hex })
}

fn format_core_val(v: &KCoreVal) -> Value {
    match v {
        KCoreVal::I32(n) => json!({ "ValI32": { "v": n } }),
        KCoreVal::I64(n) => json!({ "ValI64": { "v": format_u64(*n) } }),
        KCoreVal::FuncRef(addr) => json!({ "ValFuncRef": { "addr": addr } }),
        KCoreVal::ExternRef(addr) => json!({ "ValExternRef": { "addr": addr } }),
    }
}

fn format_comp_val(v: &KCompVal) -> Value {
    match v {
        KCompVal::Bool(b) => json!({ "CVBool": { "v": b } }),
        KCompVal::S8(n) => json!({ "CVS8": { "v": n } }),
        KCompVal::U8(n) => json!({ "CVU8": { "v": n } }),
        KCompVal::S16(n) => json!({ "CVS16": { "v": n } }),
        KCompVal::U16(n) => json!({ "CVU16": { "v": n } }),
        KCompVal::S32(n) => json!({ "CVS32": { "v": n } }),
        KCompVal::U32(n) => json!({ "CVU32": { "v": n } }),
        KCompVal::S64(n) => json!({ "CVS64": { "v": n } }),
        KCompVal::U64(n) => json!({ "CVU64": { "v": format_u64(*n) } }),
        KCompVal::Char(cp) => json!({ "CVChar": { "v": cp } }),
        KCompVal::String(s) => json!({ "CVString": { "v": format_hex_bytes(s.as_bytes()) } }),
        KCompVal::Record(fields) => json!({ "CVRecord": { "fields": format_field_list(fields) } }),
        KCompVal::Variant(case, payload) => json!({
            "CVVariant": {
                "case": case,
                "payload": format_opt_comp_val(payload.as_deref()),
            }
        }),
        KCompVal::List(elems) => json!({ "CVList": { "elems": format_comp_val_list(elems) } }),
        KCompVal::Tuple(elems) => json!({ "CVTuple": { "elems": format_comp_val_list(elems) } }),
        KCompVal::Flags(names) => json!({ "CVFlags": { "names": format_str_list(names) } }),
        KCompVal::Enum(case) => json!({ "CVEnum": { "case": case } }),
        KCompVal::OptionNone => Value::String("CVOptionNone".to_owned()),
        KCompVal::OptionSome(inner) => {
            json!({ "CVOptionSome": { "val": format_comp_val(inner) } })
        }
        KCompVal::ResultOk(inner) => {
            json!({ "CVResultOk": { "val": format_opt_comp_val(inner.as_deref()) } })
        }
        KCompVal::ResultErr(inner) => {
            json!({ "CVResultErr": { "val": format_opt_comp_val(inner.as_deref()) } })
        }
    }
}

fn format_opt_comp_val(opt: Option<&KCompVal>) -> Value {
    match opt {
        None => Value::String("OptNone".to_owned()),
        Some(v) => json!({ "OptSome": { "val": format_comp_val(v) } }),
    }
}

fn format_comp_val_list(vals: &[KCompVal]) -> Value {
    let mut out = Value::String("Nil".to_owned());
    for v in vals.iter().rev() {
        out = json!({
            "Cons": {
                "head": format_comp_val(v),
                "tail": out,
            }
        });
    }
    out
}

fn format_field_list(fields: &[(String, KCompVal)]) -> Value {
    let mut out = Value::String("Nil".to_owned());
    for (name, val) in fields.iter().rev() {
        out = json!({
            "Cons": {
                "head": {
                    "Field": {
                        "name": name,
                        "val": format_comp_val(val),
                    }
                },
                "tail": out,
            }
        });
    }
    out
}

fn format_str_list(strs: &[String]) -> Value {
    let mut out = Value::String("Nil".to_owned());
    for s in strs.iter().rev() {
        out = json!({
            "Cons": {
                "head": s,
                "tail": out,
            }
        });
    }
    out
}
