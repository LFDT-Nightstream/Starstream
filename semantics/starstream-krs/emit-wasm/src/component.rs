//! Scalar component signatures and the ABI spelling of exported names.

#![allow(dead_code)]

use crate::imports::{Format, HostPackages, RenderHostImports};
use crate::lower::{EncodeName, Join};
use k::builtin::{Bool, Int, List, int, kequal, list, string};
use starstream_syntax::{Integer, PrimitiveType, Type};
use starstream_typed_ast::test::DescriptionText;
use starstream_typed_ast::{
    CheckedResult, Definition, Parameter, ResultType, TypedDefinition, TypedParameter,
};

#[k::function(partial, internal)]
pub fn EmitWorld(
    definitions: k::Term<List<TypedDefinition>>,
    imports: k::Term<HostPackages>,
) -> k::Term<string::String> {
    RenderWorld(imports, "", "", EmitExports(definitions, 0, ""))
}

#[k::function(partial, internal)]
pub fn RenderWorld(
    imports: k::Term<HostPackages>,
    coordinator_package: k::Term<string::String>,
    coordinator_import: k::Term<string::String>,
    exports: k::Term<string::String>,
) -> k::Term<string::String> {
    Join(
        "package starstream:script;\n",
        string::concat(
            RenderHostImports(imports, Format::Packages()),
            coordinator_package,
        ),
        Join(
            "world script {\n",
            RenderHostImports(imports, Format::World()),
            coordinator_import,
            "",
        ),
        string::concat(exports, "}\n"),
    )
}

#[k::function(partial, internal)]
pub fn EmitExports(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    module: k::Term<string::String>,
) -> k::Term<string::String>;

#[k::function(partial, internal)]
pub fn EmitExport(
    definition: k::Term<TypedDefinition>,
    module: k::Term<string::String>,
    index: k::Term<Int>,
) -> k::Term<string::String>;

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
    last_export: (definitions, index, _) => "";
    #[k::requires(index < list::size(definitions))]
    next_export: (definitions, index, module) => string::concat(
        EmitExport(list::get(definitions, index), module, index), EmitExports(definitions, index + 1, module));
}

k::equations! {
    for EmitExport;
    script_export: (Definition::Script(name, parameters, result, _), _, _) =>
        Join(Join("  export %", WitName(name), ": func(", EmitSignatureParameters(parameters, 0)),
            ")", WitResult(result), ";\n");
    test_export: (Definition::Test(description, _), module, index) =>
        Join("  @external-id(\"starstream:test:", EscapeWitString(DescriptionText(description), 0), "\")\n  export %",
            string::concat(TestExportName(module, index), ": func();\n"));
    private_helper: (Definition::Helper(_, _, _, _), _, _) => "";
    module_header: (Definition::Contract(), _, _) => "";
    path_dependency_metadata: (Definition::PathDependency(_, _), _, _) => "";
    host_import_metadata: (Definition::HostImports(_), _, _) => "";
}

#[k::function(partial, internal)]
pub fn TestExportName(
    module: k::Term<string::String>,
    index: k::Term<Int>,
) -> k::Term<string::String> {
    Join(
        "test-n",
        string::from_int(index),
        EncodeName(module, 0, "x"),
        "",
    )
}

#[k::function(partial)]
fn EscapeWitString(value: k::Term<string::String>, index: k::Term<Int>) -> k::Term<string::String>;

k::equations! {
    for EscapeWitString;
    #[k::requires(index == string::length(value))]
    string_complete: (value, index) => "";
    #[k::requires(index < string::length(value))]
    string_character: (value, index) => string::concat(
        EscapeWitCharacter(string::ord(string::substr(value, index, index + 1))), EscapeWitString(value, index + 1));
}

#[k::function(partial)]
fn EscapeWitCharacter(code: k::Term<Int>) -> k::Term<string::String>;

k::equations! {
    for EscapeWitCharacter;
    #[k::requires(code == 34 || code == 92)]
    quoted_character: (code) => string::concat("\\", string::chr(code));
    #[k::requires(code < 32 || code == 127)]
    control_character: (code) => Join("\\", HexDigit(int::div(code, 16)), HexDigit(int::rem_euclid(code, 16)), "");
    #[k::equation(owise)]
    ordinary_character: (code) => string::chr(code);
}

#[k::function(partial)]
fn HexDigit(value: k::Term<Int>) -> k::Term<string::String> {
    string::chr(kequal::ite(value < 10, value + 48, value + 87))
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
