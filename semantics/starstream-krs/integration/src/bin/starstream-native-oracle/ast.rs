//! Native parser observations in the syntax facet's term vocabulary.

use serde_json::{Value, json};
use starstream_types::{
    AbiDef, AbiPart, BinaryOp, Block, Definition, EnumVariantPayload, Expr, FunctionDef,
    FunctionExport, FunctionParam, Identifier, IfCondition, ImportItems, ImportSource,
    IntegerLiteral, IntegerRadix, Literal, Pattern, Spanned, Statement, StructField, TokenDef,
    TokenPart, TypeAnnotation, UnaryOp, UtxoDef, UtxoPart,
};

type Projection<T> = Result<T, Box<dyn std::error::Error>>;

pub fn parse(inputs: &Value) -> Projection<Value> {
    let source = inputs["ast"]["$text"]
        .as_str()
        .ok_or("expected source text in inputs.ast")?;
    let parsed = starstream_compiler::parse_program(source);
    let comments = parsed.comment_map();
    let (program, errors) = parsed.into_output_errors();
    if !errors.is_empty() {
        return Ok(json!({
            "end": "rejected",
            "message": errors[0].to_string(),
            "readings": [],
        }));
    }

    let program = program.ok_or("native parser returned neither a program nor an error")?;
    // Delimiter recovery uses byte offsets from the native AST. Mask
    // exactly the parser's trivia spans so punctuation in a comment cannot
    // affect a trailing comma, semicolon or nested delimiter.
    let mut bytes = source.as_bytes().to_vec();
    for comment in comments.all() {
        bytes[comment.0.start..comment.0.end].fill(b' ');
    }
    let source = std::str::from_utf8(&bytes)?;
    let mut definitions = program.definitions.iter().rev();
    let mut ast = json!("Empty");
    if let Some(last) = definitions.next() {
        ast = declaration(&last.node, source)?;
        for item in definitions {
            ast = json!({"More": {"head": declaration(&item.node, source)?, "rest": ast}});
        }
    }
    Ok(json!({"end": "final", "cells": {"ast": ast}, "readings": []}))
}

fn declaration(definition: &Definition, source: &str) -> Projection<Value> {
    if let Definition::Contract = definition {
        return Ok(json!("Contract"));
    }
    if let Definition::Import(import) = definition {
        return match (&import.from, &import.items) {
            (ImportSource::Path(path), ImportItems::Namespace(namespace)) => Ok(
                json!({"ImportNamespace": {"namespace": identifier(namespace.as_str()), "path": path.value}}),
            ),
            (ImportSource::Path(path), ImportItems::Named(items)) => {
                match import_items(items, source) {
                    Some(items) => Ok(json!({"ImportNames": {"items": items, "path": path.value}})),
                    None => Ok(json!({"ImportDependency": {"path": path.value}})),
                }
            }
            (
                ImportSource::Wit {
                    namespace,
                    package,
                    interface,
                },
                items,
            ) => {
                let mut fields = json!({"namespace": identifier(namespace.as_str()), "package": identifier(package.as_str())});
                if let Some(interface) = interface {
                    fields["interface"] = identifier(interface.as_str());
                }
                let constructor = match (items, interface.is_some()) {
                    (ImportItems::Named(items), has_interface) => {
                        match (import_items(items, source), has_interface) {
                            (Some(items), true) => {
                                fields["items"] = items;
                                "ImportWit"
                            }
                            (Some(items), false) => {
                                fields["items"] = items;
                                "ImportWitPackageNames"
                            }
                            (None, true) => "ImportWitInterfaceDependency",
                            (None, false) => "ImportWitPackageDependency",
                        }
                    }
                    (ImportItems::Namespace(alias), has_interface) => {
                        fields["alias"] = identifier(alias.as_str());
                        if has_interface {
                            "ImportWitInterfaceNamespace"
                        } else {
                            "ImportWitPackageNamespace"
                        }
                    }
                };
                Ok(json!({constructor: fields}))
            }
        };
    }
    if let Definition::Utxo(definition) = definition {
        return utxo(definition, source);
    }
    if let Definition::Token(definition) = definition {
        return token_declaration(definition, source);
    }
    if let Definition::Abi(definition) = definition {
        return abi(definition, source);
    }
    if let Definition::Struct(structure) = definition {
        let name = identifier(structure.name.as_str());
        return Ok(match record_fields(&structure.fields, source)? {
            Some(fields) => json!({"Struct": {"name": name, "fields": fields}}),
            None => json!({"EmptyStruct": {"name": name}}),
        });
    }
    if let Definition::Enum(definition) = definition {
        let name = identifier(definition.name.as_str());
        let mut variants = Vec::new();
        for variant in &definition.variants {
            let name = identifier(variant.name.as_str());
            variants.push(match &variant.payload {
                EnumVariantPayload::Unit => json!({"UnitVariant": {"name": name}}),
                EnumVariantPayload::Tuple(types) => {
                    let trailing = source[variant.span.start..variant.span.end]
                        .trim_end()
                        .strip_suffix(')')
                        .is_some_and(has_trailing_separator);
                    match annotations(types, source, trailing)? {
                        Some(types) => json!({"TupleVariant": {"name": name, "types": types}}),
                        None => json!({"EmptyTupleVariant": {"name": name}}),
                    }
                }
                EnumVariantPayload::Struct(fields) => match record_fields(fields, source)? {
                    Some(fields) => json!({"StructVariant": {"name": name, "fields": fields}}),
                    None => json!({"EmptyStructVariant": {"name": name}}),
                },
            });
        }
        let trailing = definition
            .variants
            .last()
            .is_some_and(|variant| comma_after(source, variant.span.end));
        let variants = comma_separated(
            variants,
            "variant",
            "VariantsMore",
            "VariantTrailing",
            trailing,
        );
        return Ok(match variants {
            Some(variants) => json!({"Enum": {"name": name, "variants": variants}}),
            None => json!({"EmptyEnum": {"name": name}}),
        });
    }
    if let Definition::Test(test) = definition {
        let keyword = identifier("test");
        let description = test.description.as_ref().map(|text| &text.value);
        return Ok(match (description, empty_block(&test.body)) {
            (Some(description), true) => {
                json!({"EmptyNamedTest": {"keyword": keyword, "description": description}})
            }
            (Some(description), false) => {
                json!({"NamedTest": {"keyword": keyword, "description": description, "body": block(&test.body, source)?}})
            }
            (None, true) => json!({"EmptyAnonymousTest": {"keyword": keyword}}),
            (None, false) => {
                json!({"AnonymousTest": {"keyword": keyword, "body": block(&test.body, source)?}})
            }
        });
    }
    function(definition, source)
}

fn import_items(items: &[starstream_types::ImportNamedItem], source: &str) -> Option<Value> {
    let values = items
        .iter()
        .map(|item| {
            let name = identifier(item.imported.as_str());
            // The native parser clones the identifier when the alias is omitted.
            if item.imported.span == item.local.span {
                json!({"Named": {"name": name}})
            } else {
                json!({"Aliased": {"name": name, "local": identifier(item.local.as_str())}})
            }
        })
        .collect();
    let trailing = items
        .last()
        .is_some_and(|item| comma_after(source, item.local.span.end));
    comma_separated(values, "item", "More", "WithTrailingComma", trailing)
}

fn function(definition: &Definition, source: &str) -> Projection<Value> {
    let Definition::Function(FunctionDef {
        export,
        name,
        params,
        return_type,
        body,
    }) = definition
    else {
        return Err("expected a function declaration".into());
    };
    let parameters = project_parameters(params, true, source)?;
    let name = identifier(name.as_str());
    let script = match export {
        Some(FunctionExport::Script) => true,
        None => false,
        _ => return Err("function export is outside the AST projection".into()),
    };
    let empty = empty_block(body);
    let constructor = if empty {
        match (script, parameters.is_some(), return_type.is_some()) {
            (true, true, true) => "EmptyScriptWithParametersAndResult",
            (true, false, true) => "EmptyScriptWithResult",
            (true, true, false) => "EmptyScriptWithParameters",
            (true, false, false) => "EmptyScript",
            (false, true, true) => "EmptyFunctionWithParametersAndResult",
            (false, false, true) => "EmptyFunctionWithResult",
            (false, true, false) => "EmptyFunctionWithParameters",
            (false, false, false) => "EmptyFunction",
        }
    } else if params.iter().any(|parameter| parameter.public) {
        match (script, return_type.is_some()) {
            (true, true) => "ScriptWithPublicParameters",
            (true, false) => "UnitScriptWithPublicParameters",
            (false, true) => "FunctionWithPublicParameters",
            (false, false) => "UnitFunctionWithPublicParameters",
        }
    } else {
        match (script, parameters.is_some(), return_type.is_some()) {
            (true, true, true) => "Script",
            (true, false, true) => "ScriptWithoutParameters",
            (true, true, false) => "UnitScript",
            (true, false, false) => "UnitScriptWithoutParameters",
            (false, true, true) => "Function",
            (false, false, true) => "FunctionWithoutParameters",
            (false, true, false) => "UnitFunction",
            (false, false, false) => "UnitFunctionWithoutParameters",
        }
    };
    let mut fields = json!({"name": name});
    if !empty {
        fields["body"] = block(body, source)?;
    }
    if let Some(parameters) = parameters {
        fields["parameters"] = parameters;
    }
    if let Some(ty) = return_type {
        fields["ty"] = annotation(ty, source)?;
    }
    Ok(json!({constructor: fields}))
}

fn project_parameters(
    params: &[FunctionParam],
    allow_public: bool,
    source: &str,
) -> Projection<Option<Value>> {
    let mut parameters = None;
    let mut public_suffix = false;
    for parameter in params.iter().rev() {
        if parameter.public && !allow_public {
            return Err("public parameters are outside the AST projection".into());
        }
        let name = identifier(parameter.name.as_str());
        let ty = annotation(&parameter.ty, source)?;
        parameters = Some(match (parameters, parameter.public) {
            (Some(rest), true) => json!({"PublicMore": {"name": name, "ty": ty, "rest": rest}}),
            (Some(rest), false) if public_suffix => {
                json!({"PrivateMore": {"name": name, "ty": ty, "rest": rest}})
            }
            (Some(rest), false) => json!({"More": {"name": name, "ty": ty, "rest": rest}}),
            (None, public) => {
                let constructor = match (public, trailing_formal_separator(source, parameter)) {
                    (true, true) => "PublicTrailingParameter",
                    (true, false) => "PublicLast",
                    (false, true) => "TrailingParameter",
                    (false, false) => "Last",
                };
                json!({constructor: {"name": name, "ty": ty}})
            }
        });
        public_suffix |= parameter.public;
    }
    Ok(parameters)
}

fn trailing_formal_separator(source: &str, parameter: &FunctionParam) -> bool {
    // The native parameter list discards delimiters. Start at the last parameter's
    // name span and skip any parentheses in its type annotation.
    before_closing_delimiter(&source[parameter.name.span.end..], '(', ')')
        .is_some_and(has_trailing_separator)
}

fn before_closing_delimiter(source: &str, open: char, close: char) -> Option<&str> {
    let bytes = source.as_bytes();
    let mut i = 0;
    let mut nested = 0usize;
    while i < bytes.len() {
        if bytes[i..].starts_with(b"//") {
            i += 2;
            while i < bytes.len() && bytes[i] != b'\n' {
                i += 1;
            }
            continue;
        }
        if bytes[i..].starts_with(b"/*") {
            i += 2;
            while i + 1 < bytes.len() && !(bytes[i] == b'*' && bytes[i + 1] == b'/') {
                i += 1;
            }
            i = (i + 2).min(bytes.len());
            continue;
        }
        if bytes[i] == b'"' {
            i += 1;
            while i < bytes.len() {
                if bytes[i] == b'\\' {
                    i = (i + 2).min(bytes.len());
                    continue;
                }
                if bytes[i] == b'"' {
                    i += 1;
                    break;
                }
                i += 1;
            }
            continue;
        }
        let ch = source[i..].chars().next()?;
        if ch == open {
            nested += 1;
        } else if ch == close {
            if nested == 0 {
                return Some(&source[..i]);
            }
            nested -= 1;
        }
        i += ch.len_utf8();
    }
    None
}

fn has_trailing_separator(source: &str) -> bool {
    let bytes = source.as_bytes();
    let mut i = 0;
    let mut last_token: Option<char> = None;
    while i < bytes.len() {
        if bytes[i..].starts_with(b"//") {
            i += 2;
            while i < bytes.len() && bytes[i] != b'\n' {
                i += 1;
            }
            continue;
        }
        if bytes[i..].starts_with(b"/*") {
            i += 2;
            while i + 1 < bytes.len() && !(bytes[i] == b'*' && bytes[i + 1] == b'/') {
                i += 1;
            }
            i = (i + 2).min(bytes.len());
            continue;
        }
        if bytes[i] == b'"' {
            i += 1;
            while i < bytes.len() {
                if bytes[i] == b'\\' {
                    i = (i + 2).min(bytes.len());
                    continue;
                }
                if bytes[i] == b'"' {
                    i += 1;
                    break;
                }
                i += 1;
            }
            last_token = Some('"');
            continue;
        }
        let Some(ch) = source[i..].chars().next() else {
            break;
        };
        if !ch.is_whitespace() {
            last_token = Some(ch);
        }
        i += ch.len_utf8();
    }
    last_token == Some(',')
}

fn abi(definition: &AbiDef, source: &str) -> Projection<Value> {
    let mut signatures = None;
    for part in definition.parts.iter().rev() {
        let signature = match part {
            AbiPart::FnDecl(method) => {
                let name = identifier(method.name.as_str());
                match (
                    project_parameters(&method.params, false, source)?,
                    &method.return_type,
                ) {
                    (None, None) => json!({"Unit": {"name": name}}),
                    (None, Some(result)) => {
                        json!({"Value": {"name": name, "result": annotation(result, source)?}})
                    }
                    (Some(parameters), None) => {
                        json!({"UnitWithParameters": {"name": name, "parameters": parameters}})
                    }
                    (Some(parameters), Some(result)) => {
                        json!({"ValueWithParameters": {"name": name, "parameters": parameters, "result": annotation(result, source)?}})
                    }
                }
            }
            AbiPart::Event(event) => {
                let name = identifier(event.name.as_str());
                match project_parameters(&event.params, true, source)? {
                    None => json!({"EventWithoutParameters": {"name": name}}),
                    Some(parameters) => {
                        let constructor = if event.params.iter().any(|parameter| parameter.public) {
                            "EventWithPublicParameters"
                        } else {
                            "Event"
                        };
                        json!({constructor: {"name": name, "parameters": parameters}})
                    }
                }
            }
            AbiPart::Effect(effect) => {
                let name = identifier(effect.name.as_str());
                match (
                    project_parameters(&effect.params, true, source)?,
                    &effect.return_type,
                ) {
                    (None, None) => json!({"UnitEffect": {"name": name}}),
                    (None, Some(result)) => {
                        json!({"ValueEffect": {"name": name, "result": annotation(result, source)?}})
                    }
                    (Some(parameters), None) => {
                        json!({"UnitEffectWithParameters": {"name": name, "parameters": parameters}})
                    }
                    (Some(parameters), Some(result)) => json!({"ValueEffectWithParameters": {
                        "name": name, "parameters": parameters, "result": annotation(result, source)?,
                    }}),
                }
            }
        };
        signatures = Some(method_list(signature, signatures));
    }
    let name = identifier(definition.name.as_str());
    Ok(match signatures {
        Some(signatures) => json!({"Declare": {"name": name, "signatures": signatures}}),
        None => json!({"EmptyAbi": {"name": name}}),
    })
}

fn method_list(method: Value, rest: Option<Value>) -> Value {
    match rest {
        Some(rest) => json!({"More": {"method": method, "rest": rest}}),
        None => method,
    }
}

fn function_implementation(function: &FunctionDef, source: &str) -> Projection<Value> {
    let parameters = project_parameters(&function.params, true, source)?;
    let empty = empty_block(&function.body);
    let constructor = match (empty, parameters.is_some(), function.return_type.is_some()) {
        (true, false, false) => "EmptyBody",
        (true, true, false) => "EmptyBodyWithParameters",
        (true, false, true) => "EmptyValueBody",
        (true, true, true) => "EmptyValueBodyWithParameters",
        (false, false, false) => "UnitBody",
        (false, true, false) => "UnitBodyWithParameters",
        (false, false, true) => "ValueBody",
        (false, true, true) => "ValueBodyWithParameters",
    };
    let mut fields = json!({"name": identifier(function.name.as_str())});
    if let Some(parameters) = parameters {
        fields["parameters"] = parameters;
    }
    if let Some(result) = &function.return_type {
        fields["result"] = annotation(result, source)?;
    }
    if !empty {
        fields["body"] = block(&function.body, source)?;
    }
    Ok(json!({constructor: fields}))
}

fn implementation_list(functions: &[FunctionDef], source: &str) -> Projection<Option<Value>> {
    let mut methods = None;
    for function in functions.iter().rev() {
        methods = Some(method_list(
            function_implementation(function, source)?,
            methods,
        ));
    }
    Ok(methods)
}

fn utxo_member(member: Value, rest: Option<Value>) -> Value {
    match rest {
        Some(rest) => json!({"More": {"member": member, "rest": rest}}),
        None => member,
    }
}

fn utxo(definition: &UtxoDef, source: &str) -> Projection<Value> {
    let mut members = None;
    for part in definition.parts.iter().rev() {
        match part {
            UtxoPart::Storage(storage) => {
                let mut fields = None;
                for field in storage.iter().rev() {
                    let name = identifier(field.name.as_str());
                    let ty = annotation(&field.ty, source)?;
                    fields = Some(match fields {
                        Some(rest) => json!({"Another": {"name": name, "ty": ty, "rest": rest}}),
                        None => json!({"Last": {"name": name, "ty": ty}}),
                    });
                }
                let member = match fields {
                    Some(fields) => json!({"Storage": {"fields": fields}}),
                    None => json!("EmptyStorage"),
                };
                members = Some(utxo_member(member, members));
            }
            UtxoPart::Function(function) => {
                if function.export.is_none() {
                    members = Some(utxo_member(
                        function_implementation(function, source)?,
                        members,
                    ));
                    continue;
                }
                if function.export == Some(FunctionExport::UtxoMain) {
                    let function = function_implementation(function, source)?;
                    let member = json!({
                        "Constructor": {"main": token("MainKeyword", "main"), "function": function}
                    });
                    members = Some(utxo_member(member, members));
                    continue;
                }
                let name = identifier(function.name.as_str());
                let body = braced_block(&function.body, source)?;
                let member = match (
                    &function.export,
                    project_parameters(&function.params, true, source)?,
                    &function.return_type,
                ) {
                    (Some(FunctionExport::UtxoPublic), None, None) => {
                        json!({"UnitMethod": {"name": name, "body": body}})
                    }
                    (Some(FunctionExport::UtxoPublic), None, Some(ty)) => {
                        json!({"Method": {"name": name, "ty": annotation(ty, source)?, "body": body}})
                    }
                    (Some(FunctionExport::UtxoPublic), Some(parameters), None) => {
                        json!({"UnitMethodWithParameters": {"name": name, "parameters": parameters, "body": body}})
                    }
                    (Some(FunctionExport::UtxoPublic), Some(parameters), Some(ty)) => {
                        json!({"MethodWithParameters": {"name": name, "parameters": parameters, "ty": annotation(ty, source)?, "body": body}})
                    }
                    _ => return Err("UTXO member is outside the AST projection".into()),
                };
                members = Some(utxo_member(member, members));
            }
            UtxoPart::AbiImpl { abi, parts } => {
                let abi = identifier(abi.as_str());
                let member = match implementation_list(parts, source)? {
                    Some(methods) => json!({"AbiImpl": {"abi": abi, "methods": methods}}),
                    None => json!({"AbiImplEmpty": {"abi": abi}}),
                };
                members = Some(utxo_member(member, members));
            }
        }
    }
    let name = identifier(definition.name.as_str());
    Ok(match members {
        Some(members) => json!({"Declaration": {"name": name, "members": members}}),
        None => json!({"EmptyUtxo": {"name": name}}),
    })
}

fn token_declaration(definition: &TokenDef, source: &str) -> Projection<Value> {
    let mut parts = None;
    for part in definition.parts.iter().rev() {
        let part = match part {
            TokenPart::Storage(declarations) => {
                let mut fields = None;
                for field in declarations.iter().rev() {
                    let name = identifier(field.name.as_str());
                    let ty = annotation(&field.ty, source)?;
                    let field = if field.indexed {
                        json!({"IndexedTokenField": {"keyword": identifier("indexed"), "name": name, "ty": ty}})
                    } else {
                        json!({"TokenField": {"name": name, "ty": ty}})
                    };
                    fields = Some(match fields {
                        Some(rest) => json!({"MoreFields": {"field": field, "rest": rest}}),
                        None => field,
                    });
                }
                match fields {
                    Some(fields) => json!({"TokenStorage": {"fields": fields}}),
                    None => {
                        json!({"$ctor": {"starstream_syntax::token::Part::EmptyTokenStorage": []}})
                    }
                }
            }
            TokenPart::Function(function) => {
                let body = function_implementation(function, source)?;
                match function.export.as_ref() {
                    Some(FunctionExport::TokenMint) => {
                        json!({"Mint": {"keyword": identifier("mint"), "function": body}})
                    }
                    Some(FunctionExport::TokenBurn) => {
                        json!({"Burn": {"keyword": identifier("burn"), "function": body}})
                    }
                    None => body,
                    _ => return Err("unexpected modifier on a token function".into()),
                }
            }
            TokenPart::AbiImpl { abi, parts } => {
                let abi = identifier(abi.as_str());
                match implementation_list(parts, source)? {
                    Some(methods) => json!({"TokenAbiImpl": {"abi": abi, "methods": methods}}),
                    None => json!({"TokenAbiImplEmpty": {"abi": abi}}),
                }
            }
        };
        parts = Some(match parts {
            Some(rest) => json!({"MoreParts": {"part": part, "rest": rest}}),
            None => part,
        });
    }
    let keyword = identifier("token");
    let name = identifier(definition.name.as_str());
    Ok(match parts {
        Some(parts) => json!({"Token": {"keyword": keyword, "name": name, "parts": parts}}),
        None => json!({"EmptyToken": {"keyword": keyword, "name": name}}),
    })
}

fn annotation(ty: &TypeAnnotation, source: &str) -> Projection<Value> {
    match ty {
        TypeAnnotation::Named { name, generics } => {
            let last = name.last().ok_or("expected an annotation name")?;
            // The native AST stores argument values and erases their optional punctuation.
            let argument_source = source[last.span.end..]
                .trim_start()
                .strip_prefix('<')
                .and_then(|source| before_closing_delimiter(source, '<', '>'));
            if let Some(arguments) = annotations(
                generics,
                source,
                argument_source.is_some_and(has_trailing_separator),
            )? {
                let name = scoped_name(name)?;
                // The syntax facet represents adjacent closing delimiters with one shift token.
                if argument_source.is_some_and(|source| source.ends_with('>'))
                    && let Some(open) = compact_generic_arguments(&arguments)
                {
                    return Ok(json!({"NestedGenericType": {"name": name, "open": open}}));
                }
                return Ok(json!({"GenericType": {"name": name, "arguments": arguments}}));
            }
            if argument_source.is_some() {
                return Ok(json!({"EmptyGenericType": {"name": scoped_name(name)?}}));
            }
            if name.len() > 1 {
                return Ok(json!({"QualifiedType": {"name": scoped_name(name)?}}));
            }
            Ok(match last.as_str() {
                "()" => json!("Unit"),
                "bool" => json!("Bool"),
                "i8" | "i16" | "i32" | "i64" | "u8" | "u16" | "u32" | "u64" => {
                    json!(last.as_str().to_ascii_uppercase())
                }
                name => json!({"Named": {"name": identifier(name)}}),
            })
        }
        TypeAnnotation::Tuple { items, span } => {
            let trailing = source[span.start..span.end]
                .trim_end()
                .strip_suffix(')')
                .is_some_and(has_trailing_separator);
            tuple(items.iter().map(|ty| annotation(ty, source)), trailing)
        }
    }
}

fn compact_generic_arguments(arguments: &Value) -> Option<Value> {
    if let Some(last) = arguments.get("GenericType") {
        return Some(json!({"Tail": last}));
    }
    if let Some(last) = arguments.get("EmptyGenericType") {
        return Some(json!({"EmptyTail": last}));
    }
    let more = arguments.get("More")?;
    let rest = compact_generic_arguments(&more["rest"])?;
    Some(json!({"More": {"element": more["element"], "rest": rest}}))
}

fn annotations(
    types: &[TypeAnnotation],
    source: &str,
    trailing: bool,
) -> Projection<Option<Value>> {
    let mut values = None;
    for ty in types.iter().rev() {
        let element = annotation(ty, source)?;
        values = Some(match values {
            Some(rest) => json!({"More": {"element": element, "rest": rest}}),
            None if trailing => json!({"Trailing": {"element": element}}),
            None => element,
        });
    }
    Ok(values)
}

fn comma_after(source: &str, end: usize) -> bool {
    source[end..].trim_start().starts_with(',')
}

fn comma_separated(
    values: Vec<Value>,
    field: &str,
    more: &str,
    trailing: &str,
    has_trailing_comma: bool,
) -> Option<Value> {
    let mut values = values.into_iter().rev();
    let mut result = values.next()?;
    if has_trailing_comma {
        result = json!({trailing: {field: result}});
    }
    Some(values.fold(
        result,
        |rest, value| json!({more: {field: value, "rest": rest}}),
    ))
}

fn record_fields(fields: &[StructField], source: &str) -> Projection<Option<Value>> {
    let values = fields.iter().map(|field| -> Projection<Value> {
        Ok(json!({"Field": {"name": identifier(field.name.as_str()), "ty": annotation(&field.ty, source)?}}))
    }).collect::<Result<Vec<_>, _>>()?;
    let trailing = fields
        .last()
        .is_some_and(|field| comma_after(source, field.span.end));
    Ok(comma_separated(
        values,
        "field",
        "FieldsMore",
        "FieldTrailing",
        trailing,
    ))
}

fn block(block: &Block, source: &str) -> Projection<Value> {
    let mut tail = block
        .tail_expression
        .as_ref()
        .map(|expr| expression(expr, source))
        .transpose()?;
    for statement in block.statements.iter().rev() {
        tail = Some(project_statement(&statement.node, tail, source)?);
    }
    tail.ok_or_else(|| "empty block is outside the AST projection".into())
}

fn braced_block(body: &Block, source: &str) -> Projection<Value> {
    if empty_block(body) {
        Ok(json!({"$ctor": {"starstream_syntax::BracedBlockSyntax::EmptyBlock": []}}))
    } else {
        Ok(json!({"Block": {"body": block(body, source)?}}))
    }
}

fn empty_block(block: &Block) -> bool {
    block.statements.is_empty() && block.tail_expression.is_none()
}

fn project_statement(
    statement: &Statement,
    tail: Option<Value>,
    source: &str,
) -> Projection<Value> {
    match statement {
        Statement::Expression(expr) => {
            if let Expr::Yield { abis } = &expr.node {
                return Ok(match (yield_abis(abis, source), tail) {
                    (None, Some(next)) => json!({"BareYieldThen": {"next": next}}),
                    (None, None) => json!({"$ctor": {"starstream_syntax::Block::BareYield": []}}),
                    (Some(abis), Some(next)) => {
                        json!({"AbiYieldThen": {"abis": abis, "next": next}})
                    }
                    (Some(abis), None) => json!({"AbiYield": {"abis": abis}}),
                });
            }
            let value = expression(expr, source)?;
            if matches!(
                expr.node,
                Expr::If { .. } | Expr::Match { .. } | Expr::Block(_)
            ) && !source[expr.span.end..].trim_start().starts_with(';')
            {
                return Ok(match tail {
                    Some(next) => json!({"BlockExpressionThen": {"value": value, "next": next}}),
                    None => value,
                });
            }
            Ok(match tail {
                Some(next) => json!({"Discard": {"value": value, "next": next}}),
                None => json!({"DiscardLast": {"value": value}}),
            })
        }
        Statement::Return(result) => {
            let result = result
                .as_ref()
                .map(|expr| expression(expr, source))
                .transpose()?;
            Ok(match (result, tail) {
                (Some(value), Some(rest)) => json!({"ReturnThen": {"value": value, "rest": rest}}),
                (Some(value), None) => json!({"Return": {"value": value}}),
                (None, Some(rest)) => json!({"ReturnUnitThen": {"rest": rest}}),
                (None, None) => json!({"$ctor": {"starstream_syntax::Block::ReturnUnit": []}}),
            })
        }
        Statement::Assignment { target, value } => {
            let name = identifier(target.as_str());
            let value = expression(value, source)?;
            Ok(match tail {
                Some(next) => json!({"Assignment": {"name": name, "value": value, "next": next}}),
                None => json!({"AssignLast": {"name": name, "value": value}}),
            })
        }
        Statement::Resume { .. } => Ok(match tail {
            Some(next) => json!({"ResumeThen": {"next": next}}),
            None => json!({"$ctor": {"starstream_syntax::Block::Resume": []}}),
        }),
        Statement::While { condition, body } => {
            let condition = expression(condition, source)?;
            let body = braced_block(body, source)?;
            Ok(match tail {
                Some(next) => {
                    json!({"WhileThen": {"condition": condition, "body": body, "next": next}})
                }
                None => json!({"While": {"condition": condition, "body": body}}),
            })
        }
        Statement::TryWith { subject, effects } => {
            let subject = (!empty_block(subject))
                .then(|| block(subject, source))
                .transpose()?;
            let mut handlers = None;
            for handler in effects.iter().rev() {
                let effect = scoped_name(&handler.effect)?;
                let trailing = trailing_pattern_separator(source, &handler.effect, '(', ')');
                let fields = handler
                    .params
                    .iter()
                    .map(|pattern| project_pattern(pattern, source))
                    .collect::<Result<Vec<_>, _>>()?;
                let parameters = comma_separated(
                    fields,
                    "value",
                    "MorePatternArguments",
                    "TrailingPatternArgument",
                    trailing,
                );
                let body = (!empty_block(&handler.body))
                    .then(|| block(&handler.body, source))
                    .transpose()?;
                let at = match (parameters, body) {
                    (Some(parameters), Some(body)) => {
                        json!({"With": {"effect": effect, "parameters": parameters, "body": body}})
                    }
                    (None, Some(body)) => {
                        json!({"WithNoParameters": {"effect": effect, "body": body}})
                    }
                    (Some(parameters), None) => {
                        json!({"WithEmpty": {"effect": effect, "parameters": parameters}})
                    }
                    (None, None) => json!({"WithNoParametersEmpty": {"effect": effect}}),
                };
                handlers = Some(match handlers {
                    Some(rest) => json!({"More": {"handler": at, "rest": rest}}),
                    None => at,
                });
            }
            let subject = match (subject, handlers) {
                (Some(subject), Some(handlers)) => {
                    json!({"Try": {"subject": subject, "handlers": handlers}})
                }
                (Some(subject), None) => json!({"TryWithoutHandlers": {"subject": subject}}),
                (None, Some(handlers)) => json!({"TryEmpty": {"handlers": handlers}}),
                (None, None) => {
                    json!({"$ctor": {"starstream_syntax::effects::HandlerScope::TryEmptyWithoutHandlers": []}})
                }
            };
            Ok(match tail {
                Some(next) => json!({"TryThen": {"subject": subject, "next": next}}),
                None => subject,
            })
        }
        Statement::VariableDeclaration {
            public,
            mutable,
            pattern,
            ty,
            value,
            else_branch,
        } => binding(
            BindingDeclaration {
                pattern,
                public: *public,
                mutable: *mutable,
                ty: ty.as_ref(),
                value,
                else_branch: else_branch.as_ref(),
            },
            tail,
            source,
        ),
    }
}

struct BindingDeclaration<'a> {
    pattern: &'a Pattern,
    public: bool,
    mutable: bool,
    ty: Option<&'a TypeAnnotation>,
    value: &'a Spanned<Expr>,
    else_branch: Option<&'a Block>,
}

fn binding(decl: BindingDeclaration<'_>, tail: Option<Value>, source: &str) -> Projection<Value> {
    let BindingDeclaration {
        pattern,
        public,
        mutable,
        ty,
        value,
        else_branch,
    } = decl;
    let scalar_name = match pattern {
        Pattern::Name(name) if name.len() == 1 => Some(name[0].as_str()),
        Pattern::Wildcard { .. } => Some("_"),
        _ => None,
    };
    if let (Some(fallback), Some(name)) = (else_branch, scalar_name) {
        let name = identifier(name);
        let binding = if let Some(ty) = ty {
            json!({"AnnotatedBindingName": {"name": name, "ty": annotation(ty, source)?}})
        } else {
            name
        };
        let mut fields = json!({
            "mode": tuple_binding_mode(public, mutable),
            "binding": binding,
            "value": expression(value, source)?,
            "fallback": braced_block(fallback, source)?,
        });
        let constructor = if let Some(next) = tail {
            fields["next"] = next;
            "LetElseName"
        } else {
            "LetElseNameLast"
        };
        return Ok(json!({constructor: fields}));
    }
    if matches!(pattern, Pattern::Literal { .. }) && (public || mutable || else_branch.is_none()) {
        let pattern = project_pattern(pattern, source)?;
        let binding = if let Some(ty) = ty {
            json!({"AnnotatedBindingLiteral": {"pattern": pattern, "ty": annotation(ty, source)?}})
        } else {
            pattern
        };
        let mut fields = json!({"binding": binding, "value": expression(value, source)?});
        let constructor = match (else_branch, tail.is_some()) {
            (Some(fallback), has_next) => {
                fields["modifier"] = json!(tuple_binding_modifier(public, mutable));
                fields["fallback"] = braced_block(fallback, source)?;
                if has_next {
                    "LetElseModifiedLiteral"
                } else {
                    "LetElseModifiedLiteralLast"
                }
            }
            (None, has_next) => {
                fields["mode"] = json!(tuple_binding_mode(public, mutable));
                if has_next {
                    "LetLiteral"
                } else {
                    "LetLiteralLast"
                }
            }
        };
        if let Some(next) = tail {
            fields["next"] = next;
        }
        return Ok(json!({constructor: fields}));
    }
    let destructuring_pattern = matches!(
        pattern,
        Pattern::AnonTuple { .. } | Pattern::Tuple { .. } | Pattern::Struct { .. }
    ) || matches!(pattern, Pattern::Name(name) if name.len() > 1);
    let has_next = tail.is_some();
    let mut fields = json!({"value": expression(value, source)?});
    if let Some(next) = tail {
        fields["next"] = next;
    }
    if let Some(ty) = ty {
        fields["ty"] = annotation(ty, source)?;
    }
    let constructor = match (pattern, else_branch, scalar_name) {
        (_, None, Some(name)) => {
            fields["name"] = identifier(name);
            match (public, mutable, ty.is_some(), has_next) {
                (false, false, false, true) => "Let",
                (false, false, false, false) => "LetLast",
                (false, true, false, true) => "LetMutable",
                (false, true, false, false) => "LetMutableLast",
                (true, false, false, true) => "LetPublic",
                (true, false, false, false) => "LetPublicLast",
                (true, true, false, true) => "LetPublicMutable",
                (true, true, false, false) => "LetPublicMutableLast",
                (false, false, true, true) => "LetTyped",
                (false, false, true, false) => "LetTypedLast",
                (false, true, true, true) => "LetMutableTyped",
                (false, true, true, false) => "LetMutableTypedLast",
                (true, false, true, true) => "LetPublicTyped",
                (true, false, true, false) => "LetPublicTypedLast",
                (true, true, true, true) => "LetPublicMutableTyped",
                (true, true, true, false) => "LetPublicMutableTypedLast",
            }
        }
        (_, None, _) if destructuring_pattern => {
            fields["pattern"] = project_pattern(pattern, source)?;
            if ty.is_some() {
                fields["mode"] = json!(tuple_binding_mode(public, mutable));
                if has_next {
                    "LetAnnotatedProduct"
                } else {
                    "LetAnnotatedProductLast"
                }
            } else {
                match (public, mutable, has_next) {
                    (false, false, true) => "LetDestructure",
                    (false, false, false) => "LetDestructureLast",
                    (false, true, true) => "LetMutableProduct",
                    (false, true, false) => "LetMutableProductLast",
                    (true, false, true) => "LetPublicProduct",
                    (true, false, false) => "LetPublicProductLast",
                    (true, true, true) => "LetPublicMutableProduct",
                    (true, true, false) => "LetPublicMutableProductLast",
                }
            }
        }
        (_, Some(fallback), _) if destructuring_pattern => {
            fields["pattern"] = project_pattern(pattern, source)?;
            fields["fallback"] = braced_block(fallback, source)?;
            if ty.is_some() {
                fields["mode"] = json!(tuple_binding_mode(public, mutable));
                if has_next {
                    "LetElseAnnotatedProduct"
                } else {
                    "LetElseAnnotatedProductLast"
                }
            } else if public || mutable {
                fields["modifier"] = json!(tuple_binding_modifier(public, mutable));
                if has_next {
                    "LetElseModifiedProduct"
                } else {
                    "LetElseModifiedProductLast"
                }
            } else if has_next {
                "LetElseDestructure"
            } else {
                "LetElseDestructureLast"
            }
        }
        (Pattern::Literal { .. }, Some(fallback), _) if !public && !mutable => {
            fields["pattern"] = project_pattern(pattern, source)?;
            fields["fallback"] = braced_block(fallback, source)?;
            match (ty.is_some(), has_next) {
                (false, true) => "LetElse",
                (false, false) => "LetElseLast",
                (true, true) => "LetElseTyped",
                (true, false) => "LetElseTypedLast",
            }
        }
        _ => return Err("binding pattern is outside the AST projection".into()),
    };
    Ok(json!({constructor: fields}))
}

fn tuple_binding_mode(public: bool, mutable: bool) -> &'static str {
    match (public, mutable) {
        (false, false) => "PrivateTupleBinding",
        (false, true) => "PrivateMutableTupleBinding",
        (true, false) => "PublicTupleBinding",
        (true, true) => "PublicMutableTupleBinding",
    }
}

fn tuple_binding_modifier(public: bool, mutable: bool) -> &'static str {
    match (public, mutable) {
        (true, true) => "PublicMutableTupleModifier",
        (true, false) => "PublicTupleModifier",
        (false, _) => "MutableTupleModifier",
    }
}

fn trailing_pattern_separator(source: &str, name: &[Identifier], open: char, close: char) -> bool {
    // Native named patterns keep the callee spans and discard the list delimiters.
    name.last()
        .and_then(|last| source.get(last.span.end..))
        .and_then(|tail| tail.trim_start().strip_prefix(open))
        .and_then(|fields| before_closing_delimiter(fields, open, close))
        .is_some_and(has_trailing_separator)
}

fn project_pattern(pattern: &Pattern, source: &str) -> Projection<Value> {
    match pattern {
        Pattern::Name(name) => scoped_name(name),
        Pattern::Wildcard { .. } => Ok(token("Id", "_")),
        Pattern::Literal { value, .. } => literal(value),
        Pattern::AnonTuple { fields, span } => {
            let trailing = source
                .get(span.start..span.end)
                .and_then(|tuple| tuple.trim_end().strip_suffix(')'))
                .is_some_and(has_trailing_separator);
            tuple(
                fields.iter().map(|field| project_pattern(field, source)),
                trailing,
            )
        }
        Pattern::Tuple { name, fields } => {
            let trailing = trailing_pattern_separator(source, name, '(', ')');
            let name = scoped_name(name)?;
            let fields = fields
                .iter()
                .map(|field| project_pattern(field, source))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(
                match comma_separated(
                    fields,
                    "value",
                    "MorePatternArguments",
                    "TrailingPatternArgument",
                    trailing,
                ) {
                    Some(fields) => json!({"NamedTuplePattern": {"name": name, "fields": fields}}),
                    None => json!({"EmptyNamedTuplePattern": {"name": name}}),
                },
            )
        }
        Pattern::Struct { name, fields } => {
            let trailing = trailing_pattern_separator(source, name, '{', '}');
            let name = scoped_name(name)?;
            let fields = fields.iter().map(|field| -> Projection<Value> {
                let name = identifier(field.name.as_str());
                if matches!(&*field.pattern, Pattern::Name(names)
                    if matches!(names.as_slice(), [binding] if binding.span == field.name.span)) {
                    return Ok(json!({"FieldShorthand": {"name": name}}));
                }
                Ok(json!({"FieldPattern": {"name": name, "pattern": project_pattern(&field.pattern, source)?}}))
            }).collect::<Result<Vec<_>, _>>()?;
            Ok(
                match comma_separated(
                    fields,
                    "field",
                    "MorePatternFields",
                    "TrailingPatternField",
                    trailing,
                ) {
                    Some(fields) => json!({"RecordPattern": {"name": name, "fields": fields}}),
                    None => json!({"EmptyRecordPattern": {"name": name}}),
                },
            )
        }
    }
}

fn tuple(items: impl Iterator<Item = Projection<Value>>, trailing: bool) -> Projection<Value> {
    let mut items = items.collect::<Result<Vec<_>, _>>()?.into_iter();
    let first = items.next().ok_or("missing first tuple element")?;
    let mut last = items.next_back().ok_or("missing second tuple element")?;
    if trailing {
        last = json!({"Trailing": {"element": last}});
    }
    let rest = items.rev().fold(
        last,
        |rest, element| json!({"More": {"element": element, "rest": rest}}),
    );
    Ok(json!({"Tuple": {"first": first, "rest": rest}}))
}

fn yield_abis(abis: &[Identifier], source: &str) -> Option<Value> {
    let values = abis.iter().map(|abi| identifier(abi.as_str())).collect();
    let trailing = abis
        .last()
        .is_some_and(|abi| comma_after(source, abi.span.end));
    comma_separated(values, "abi", "More", "TrailingAbi", trailing)
}

fn identifier(name: &str) -> Value {
    match name {
        "main" => token("MainKeyword", name),
        "test" => token("TestKeyword", name),
        "token" => token("TokenKeyword", name),
        "mint" => token("MintKeyword", name),
        "burn" => token("BurnKeyword", name),
        "indexed" => token("IndexedKeyword", name),
        "utxo" => json!({"UtxoIdentifier": []}),
        "script" => json!({"ScriptIdentifier": []}),
        "contract" => json!({"ContractIdentifier": []}),
        "event" => json!({"EventIdentifier": []}),
        "effect" => json!({"EffectIdentifier": []}),
        "storage" => json!({"StorageIdentifier": []}),
        "impl" => json!({"ImplIdentifier": []}),
        "bool" => json!({"BoolIdentifier": []}),
        "i8" => json!({"I8Identifier": []}),
        "i16" => json!({"I16Identifier": []}),
        "i32" => json!({"I32Identifier": []}),
        "i64" => json!({"I64Identifier": []}),
        "u8" => json!({"U8Identifier": []}),
        "u16" => json!({"U16Identifier": []}),
        "u32" => json!({"U32Identifier": []}),
        "u64" => json!({"U64Identifier": []}),
        _ => token("Id", name),
    }
}

fn scoped_name(name: &[Identifier]) -> Projection<Value> {
    let mut names = name.iter().rev();
    let last = names.next().ok_or("expected a scoped name")?;
    Ok(names.fold(
        identifier(last.as_str()),
        |rest, prefix| json!({"Qualified": {"prefix": identifier(prefix.as_str()), "rest": rest}}),
    ))
}

fn token(sort: &str, text: impl serde::Serialize) -> Value {
    json!({"$token": {"sort": sort, "text": text}})
}

fn literal(literal: &Literal) -> Projection<Value> {
    match literal {
        Literal::Boolean(value) => Ok(json!(value)),
        Literal::Integer(value) => Ok(integer(value)),
        Literal::Unit => Ok(json!({"Unit": []})),
    }
}

fn integer(literal: &IntegerLiteral) -> Value {
    if literal.radix != IntegerRadix::Decimal {
        return token("RadixInteger", literal.to_string());
    }
    let digits = literal.digits.trim_start_matches('0');
    if digits.is_empty() {
        return json!(0);
    }
    json!({"$int": digits})
}

fn arguments(args: &[Spanned<Expr>], source: &str) -> Projection<Option<Value>> {
    let trailing = args
        .last()
        .is_some_and(|arg| comma_after(source, arg.span.end));
    let mut values = None;
    for arg in args.iter().rev() {
        let value = expression(arg, source)?;
        values = Some(match values {
            None if trailing => json!({"Trailing": {"value": value}}),
            None => value,
            Some(rest) => json!({"More": {"value": value, "rest": rest}}),
        });
    }
    Ok(values)
}

fn expression(expr: &Spanned<Expr>, source: &str) -> Projection<Value> {
    match &expr.node {
        Expr::Runtime { callee, args } => {
            let Expr::ScopedName(name) = &callee.node else {
                return Err("runtime callee is outside the AST projection".into());
            };
            let qualified = name.len() > 1;
            let name = scoped_name(name)?;
            Ok(match arguments(args, source)? {
                Some(arguments) => {
                    json!({"RuntimeCallWithArguments": {"name": name, "arguments": arguments}})
                }
                None if qualified => json!({"QualifiedRuntimeCall": {"name": name}}),
                None => json!({"RuntimeCall": {"name": name}}),
            })
        }
        Expr::Raise { callee, args } => {
            let Expr::ScopedName(name) = &callee.node else {
                return Err("effect callee is outside the AST projection".into());
            };
            let name = scoped_name(name)?;
            Ok(match arguments(args, source)? {
                Some(arguments) => json!({"Raise": {"name": name, "arguments": arguments}}),
                None => json!({"RaiseNoArguments": {"name": name}}),
            })
        }
        Expr::Call { callee, args } => {
            let arguments = arguments(args, source)?;
            match &callee.node {
                Expr::ScopedName(scoped) => match scoped.as_slice() {
                    [name] => {
                        let name = identifier(name.as_str());
                        Ok(match arguments {
                            None => json!({"CallNoArguments": {"name": name}}),
                            Some(arguments) => {
                                json!({"Call": {"name": name, "arguments": arguments}})
                            }
                        })
                    }
                    [utxo, name] => {
                        let utxo = identifier(utxo.as_str());
                        let name = identifier(name.as_str());
                        Ok(match arguments {
                            None => {
                                json!({"ConstructorCallNoArguments": {"utxo": utxo, "name": name}})
                            }
                            Some(arguments) => {
                                json!({"ConstructorCall": {"utxo": utxo, "name": name, "arguments": arguments}})
                            }
                        })
                    }
                    [prefix, rest @ ..] => {
                        let prefix = identifier(prefix.as_str());
                        let rest = scoped_name(rest)?;
                        Ok(match arguments {
                            None => {
                                json!({"QualifiedCallNoArguments": {"prefix": prefix, "rest": rest}})
                            }
                            Some(arguments) => json!({"QualifiedCall": {
                                "prefix": prefix, "rest": rest, "arguments": arguments,
                            }}),
                        })
                    }
                    [] => Err("expected a callee name".into()),
                },
                Expr::FieldAccess { target, field } => {
                    let receiver = expression(target, source)?;
                    let name = identifier(field.as_str());
                    Ok(match arguments {
                        None => {
                            json!({"MethodCallNoArguments": {"receiver": receiver, "name": name}})
                        }
                        Some(arguments) => {
                            json!({"MethodCall": {"receiver": receiver, "name": name, "arguments": arguments}})
                        }
                    })
                }
                _ => Ok(json!({
                    "PostfixCall": {
                        "callee": expression(callee, source)?,
                        "arguments": match arguments {
                            Some(values) => json!({ "Positional": { "values": values } }),
                            None => json!("Empty"),
                        },
                    },
                })),
            }
        }
        Expr::Emit { callee, args } => {
            let Expr::ScopedName(name) = &callee.node else {
                return Err("event callee is outside the AST projection".into());
            };
            let qualified = name.len() > 1;
            let event = scoped_name(name)?;
            Ok(match (qualified, arguments(args, source)?) {
                (true, None) => json!({"QualifiedEmitNoArguments": {"event": event}}),
                (true, Some(arguments)) => {
                    json!({"QualifiedEmit": {"event": event, "arguments": arguments}})
                }
                (false, None) => json!({"EmitNoArguments": {"event": event}}),
                (false, Some(arguments)) => {
                    json!({"Emit": {"event": event, "arguments": arguments}})
                }
            })
        }
        Expr::Error => Ok(json!({"$ctor": {"starstream_syntax::Expr::Error": []}})),
        Expr::Literal(value) => literal(value),
        Expr::Disclose { expr } => Ok(json!({"Disclose": {"operand": expression(expr, source)?}})),
        Expr::ScopedName(name) => scoped_name(name),
        Expr::StructConstructor { name, fields } => {
            let name = scoped_name(name)?;
            let values = fields.iter().map(|field| -> Projection<Value> {
                Ok(json!({"Initializer": {
                    "name": identifier(field.name.as_str()), "value": expression(&field.value, source)?,
                }}))
            }).collect::<Result<Vec<_>, _>>()?;
            let trailing = fields
                .last()
                .is_some_and(|field| comma_after(source, field.value.span.end));
            Ok(
                match comma_separated(
                    values,
                    "field",
                    "InitializersMore",
                    "InitializerTrailing",
                    trailing,
                ) {
                    Some(fields) => json!({"StructLiteral": {"name": name, "fields": fields}}),
                    None => json!({"EmptyStructLiteral": {"name": name}}),
                },
            )
        }
        Expr::FieldAccess { target, field } => Ok(json!({"FieldAccess": {
            "receiver": expression(target, source)?, "name": identifier(field.as_str()),
        }})),
        Expr::Unary {
            op: UnaryOp::Negate,
            expr: operand,
        } => Ok(json!({"Negate": {"operand": expression(operand, source)?}})),
        Expr::Unary {
            op: UnaryOp::Not,
            expr: operand,
        } => Ok(json!({"Not": {"operand": expression(operand, source)?}})),
        Expr::Grouping(value) => Ok(json!({"Parentheses": {"value": expression(value, source)?}})),
        Expr::Tuple(items) => tuple(
            items.iter().map(|item| expression(item, source)),
            items
                .last()
                .is_some_and(|item| comma_after(source, item.span.end)),
        ),
        Expr::Yield { abis } => Ok(match yield_abis(abis, source) {
            Some(abis) => json!({"YieldWithAbis": {"abis": abis}}),
            None => json!({"$ctor": {"starstream_syntax::abi::YieldExpression::YieldNoAbis": []}}),
        }),
        Expr::Block(body) => braced_block(body, source),
        Expr::Binary { op, left, right } => {
            let name = match op {
                BinaryOp::Equal => "Equal",
                BinaryOp::NotEqual => "NotEqual",
                BinaryOp::Less => "LessThan",
                BinaryOp::LessEqual => "LessEqual",
                BinaryOp::Greater => "GreaterThan",
                BinaryOp::GreaterEqual => "GreaterEqual",
                BinaryOp::Add => "Add",
                BinaryOp::Subtract => "Subtract",
                BinaryOp::Multiply => "Multiply",
                BinaryOp::Divide => "Divide",
                BinaryOp::Remainder => "Remainder",
                BinaryOp::ShiftLeft => "ShiftLeft",
                BinaryOp::ShiftRight => "ShiftRight",
                BinaryOp::BitAnd => "BitAnd",
                BinaryOp::BitXor => "BitXor",
                BinaryOp::BitOr => "BitOr",
                BinaryOp::And => "And",
                BinaryOp::Or => "Or",
            };
            Ok(json!({name: {"lhs": expression(left, source)?, "rhs": expression(right, source)?}}))
        }
        Expr::If {
            branches,
            else_branch,
        } => conditional(branches, else_branch.as_deref(), source),
        Expr::Match { scrutinee, arms } => {
            let mut list = None;
            for arm in arms.iter().rev() {
                let arm = json!({"Arm": {"pattern": project_pattern(&arm.pattern, source)?, "body": braced_block(&arm.body, source)?}});
                list = Some(match list {
                    Some(rest) => json!({"More": {"arm": arm, "rest": rest}}),
                    None if comma_after(
                        source,
                        arms.last().ok_or("missing match arm")?.body.span.end,
                    ) =>
                    {
                        json!({"Trailing": {"arm": arm}})
                    }
                    None => arm,
                });
            }
            let value = expression(scrutinee, source)?;
            Ok(match list {
                Some(arms) => json!({"Match": {"value": value, "arms": arms}}),
                None => json!({"EmptyMatch": {"value": value}}),
            })
        }
    }
}

fn conditional(
    branches: &[(IfCondition, Block)],
    otherwise: Option<&Block>,
    source: &str,
) -> Projection<Value> {
    let mut rest = otherwise
        .map(|body| -> Projection<Value> {
            Ok(json!({"Else": {"body": braced_block(body, source)?}}))
        })
        .transpose()?;
    for (index, (condition, yes)) in branches.iter().enumerate().rev() {
        let yes = braced_block(yes, source)?;
        let mut fields = match condition {
            IfCondition::Bool(condition) => {
                json!({"condition": expression(condition, source)?, "yes": yes})
            }
            IfCondition::Is { name, abi_name } => {
                json!({"name": identifier(name.as_str()), "abi": identifier(abi_name.as_str()), "yes": yes})
            }
        };
        let constructor = match (index == 0, condition, rest.is_some()) {
            (true, IfCondition::Bool(_), true) => "Conditional",
            (true, IfCondition::Bool(_), false) => "ConditionalWithoutElse",
            (true, IfCondition::Is { .. }, true) => "ConditionalIs",
            (true, IfCondition::Is { .. }, false) => "ConditionalIsWithoutElse",
            (false, IfCondition::Bool(_), true) => "ElseIf",
            (false, IfCondition::Bool(_), false) => "ElseIfWithoutElse",
            (false, IfCondition::Is { .. }, true) => "ElseIfIs",
            (false, IfCondition::Is { .. }, false) => "ElseIfIsWithoutElse",
        };
        if let Some(previous) = rest {
            fields["rest"] = previous;
        }
        rest = Some(json!({constructor: fields}));
    }
    rest.ok_or_else(|| "conditional had no branches".into())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn observed(source: &str) -> Value {
        let answer = parse(&json!({"ast": {"$text": source}})).unwrap();
        assert_eq!(answer["end"], "final", "{answer}");
        answer["cells"]["ast"].clone()
    }

    #[test]
    fn native_comments_preserve_delimiters() {
        for (plain, commented, different) in [
            (
                "fn f(){ g(1,); }",
                "fn f(){ g(1 /* ), λ */ // ;\n,); }",
                "fn f(){ g(1); }",
            ),
            (
                "fn f(){ if (true) { } ; }",
                "fn f(){ if (true) { } /* ; */ ; }",
                "fn f(){ if (true) { } }",
            ),
            (
                "fn f(){ g(1); }",
                "fn f(){ g(1 /* , */); }",
                "fn f(){ g(1,); }",
            ),
        ] {
            assert_eq!(observed(plain), observed(commented));
            assert_ne!(observed(plain), observed(different));
        }
    }
}
