//! Scalar component signatures and the ABI spelling of exported names.

#![allow(dead_code)]

use crate::lower::Join;
use k::builtin::{Bool, Int, List, kequal, list, string};
use starstream_syntax::{Integer, PrimitiveType, Type};
use starstream_typed_ast::{
    CheckedResult, Definition, Parameter, ResultType, TypedDefinition, TypedParameter,
};

#[k::function(partial, internal)]
pub fn EmitWorld(definitions: k::Term<List<TypedDefinition>>) -> k::Term<string::String> {
    Join(
        "package starstream:script;\nworld script {\n",
        EmitExports(definitions, 0),
        "}\n",
        "",
    )
}

#[k::function(partial, internal)]
pub fn EmitExports(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitExport(definition: k::Term<TypedDefinition>) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitSignatureParameters(
    parameters: k::Term<List<TypedParameter>>,
    index: k::Term<Int>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitSignatureParameter(parameter: k::Term<TypedParameter>) -> k::Term<string::String>;

#[k::function(total, internal)]
pub fn WitType(ty: k::Term<PrimitiveType>) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn WitName(name: k::Term<string::String>) -> k::Term<string::String> {
    NamePrefix(name, 0, "", false, false)
}

#[k::function(partial, internal)]
pub fn NamePrefix(
    name: k::Term<string::String>,
    index: k::Term<Int>,
    rendered: k::Term<string::String>,
    separator: k::Term<Bool>,
    lower: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn AppendCharacter(
    code: k::Term<Int>,
    name: k::Term<string::String>,
    index: k::Term<Int>,
    rendered: k::Term<string::String>,
    separator: k::Term<Bool>,
    lower: k::Term<Bool>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn AppendLetter(
    rendered: k::Term<string::String>,
    code: k::Term<Int>,
    separator: k::Term<Bool>,
) -> k::Term<string::String> {
    Join(
        rendered,
        kequal::ite(separator, "-", ""),
        string::chr(code),
        "",
    )
}

k::equations! {
    for EmitExports;
    #[k::requires(index == list::size(definitions))]
    last_export: (definitions, index) => "";
    #[k::requires(index < list::size(definitions))]
    next_export: (definitions, index) => string::concat(
        EmitExport(list::get(definitions, index)), EmitExports(definitions, index + 1));
}

k::equations! {
    for EmitExport;
    script_export: (Definition::Script(name, parameters, result, _)) =>
        Join(Join("  export %", WitName(name), ": func(", EmitSignatureParameters(parameters, 0)),
            ")", WitResult(result), ";\n");
}

k::equations! {
    for EmitSignatureParameters;
    #[k::requires(index == list::size(parameters))]
    last_parameter: (parameters, index) => "";
    #[k::requires(index < list::size(parameters))]
    next_parameter: (parameters, index) => Join(
        kequal::ite(index == 0, "", ", "), EmitSignatureParameter(list::get(parameters, index)),
        EmitSignatureParameters(parameters, index + 1), "");
}

k::equations! {
    for EmitSignatureParameter;
    scalar_parameter: (Parameter::Parameter(name, _, ty)) => Join("%", WitName(name), ": ", WitType(ty));
}

#[k::function(total, internal)]
pub fn WitResult(result: k::Term<CheckedResult>) -> k::Term<string::String>;

k::equations! {
    for WitResult;
    unit_result: (ResultType::Unit()) => "";
}

#[k::equation]
fn wit_scalar_result(
    ty: PrimitiveType,
    k::term![WitResult(ty)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(" -> ", WitType(ty))
}

k::equations! {
    for WitType;
    boolean: (Type::Bool()) => "bool";
    signed8: (Integer::I8()) => "s8";
    signed16: (Integer::I16()) => "s16";
    signed32: (Integer::I32()) => "s32";
    signed64: (Integer::I64()) => "s64";
    unsigned8: (Integer::U8()) => "u8";
    unsigned16: (Integer::U16()) => "u16";
    unsigned32: (Integer::U32()) => "u32";
    unsigned64: (Integer::U64()) => "u64";
}

k::equations! {
    for NamePrefix;
    #[k::requires(index == string::length(name))]
    complete_name: (name, index, rendered, _, _) => rendered;
    #[k::requires(index < string::length(name))]
    next_character: (name, index, rendered, separator, lower) =>
        AppendCharacter(string::ord(string::substr(name, index, index + 1)),
            name, index + 1, rendered, separator, lower);
}

k::equations! {
    for AppendCharacter;
    #[k::requires(code >= 97 && code <= 122)]
    lowercase_letter: (code, name, index, rendered, separator, _) =>
        NamePrefix(name, index, AppendLetter(rendered, code, separator), false, true);
    #[k::requires(code >= 65 && code <= 90)]
    uppercase_letter: (code, name, index, rendered, separator, lower) =>
        NamePrefix(name, index, AppendLetter(rendered, code + 32, separator || lower), false, false);
    #[k::requires(code >= 48 && code <= 57)]
    digit: (code, name, index, rendered, _, _) =>
        NamePrefix(name, index, Join(kequal::ite(string::eq(rendered, ""), "x", rendered),
            string::chr(code), "", ""), false, false);
    #[k::requires(code == 45 || code == 58 || code == 95)]
    separator: (code, name, index, rendered, _, _) =>
        NamePrefix(name, index, rendered, string::ne(rendered, ""), false);
    #[k::equation(owise)]
    ignored_character: (_, name, index, rendered, separator, _) =>
        NamePrefix(name, index, rendered, separator, false);
}
