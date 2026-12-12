//! Checked effect identities, signatures, and handler clauses.

use crate::call::{DeclId, DeclarationId};
use crate::value_type::ValueType;
use crate::{TypedBody, TypedParameter};
use k::builtin::{Bool, Int, List, string};

k::sorts! {
    EffectIdentity;
    TypedHandler;
    CaptureSource;
}

#[k::constructors(sort = EffectIdentity, result = k::KResult, internal)]
pub enum EffectName {
    /// Source declaration for dispatch and normalized names for component exposure.
    #[k::symbol("checkedEffectIdentity")]
    #[k::syntax("#effectOfAbi({declaration}, {abi}, {name})")]
    Abi {
        declaration: DeclarationId,
        abi: string::String,
        name: string::String,
    },
    #[k::syntax("#effectOfWit({namespace}, {package}, {interface}, {name})")]
    Wit {
        namespace: string::String,
        package: string::String,
        interface: string::String,
        name: string::String,
    },
}

/// Source of an immutable data value or mutable data place in the enclosing activation.
#[k::constructors(sort = CaptureSource, result = k::KResult, internal)]
pub enum Capture {
    #[k::syntax("#captureLocal({slot}, {ty})")]
    Local { slot: Int, ty: ValueType },
    #[k::syntax("#captureArgument({slot}, {ty})")]
    Argument { slot: Int, ty: ValueType },
    #[k::syntax("#captureInheritedArgument({slot}, {ty})")]
    Inherited { slot: Int, ty: ValueType },
    #[k::syntax("#captureLocalPlace({slot}, {ty})")]
    LocalPlace { slot: Int, ty: ValueType },
    #[k::syntax("#captureInheritedPlace({slot}, {ty})")]
    InheritedPlace { slot: Int, ty: ValueType },
}

#[k::constructors(sort = TypedHandler, result = k::KResult, internal)]
pub enum Handler {
    #[k::syntax("#typedHandlerClause({effect}, {parameters}, {result}, {body})")]
    Clause {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        result: ValueType,
        body: TypedBody,
    },
    #[k::syntax(
        "#typedCapturingHandlerClause({effect}, {parameters}, {result}, {captures}, {body})"
    )]
    CapturingClause {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        result: ValueType,
        captures: List<CaptureSource>,
        body: TypedBody,
    },
}

#[k::function(partial, internal)]
pub fn EffectFor(
    module: k::Term<string::String>,
    abi: k::Term<string::String>,
    name: k::Term<string::String>,
) -> k::Term<EffectIdentity> {
    EffectName::Abi(
        DeclId::AbiEffect(module, abi, name),
        ComponentName(abi),
        ComponentName(name),
    )
}

/// The native component emitter's identifier spelling, shared by effect declarations and calls.
#[k::function(partial, internal)]
pub fn ComponentName(source: k::Term<string::String>) -> k::Term<string::String> {
    ComponentNameFrom(source, 0, false, false, "")
}

#[k::function(partial, internal)]
pub fn ComponentNameFrom(
    source: k::Term<string::String>,
    index: k::Term<Int>,
    previous_lower: k::Term<Bool>,
    separator: k::Term<Bool>,
    output: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for ComponentNameFrom;
    #[k::requires(index == string::length(source))]
    name_complete: (source, index, _, _, output) => output;
    #[k::requires(index < string::length(source))]
    visit_name_character: (source, index, previous_lower, separator, output) =>
        AppendComponentCharacter(source, index + 1, string::ord(string::substr(source, index, index + 1)),
            previous_lower, separator, output);
}

#[k::function(partial, internal)]
pub fn AppendComponentCharacter(
    source: k::Term<string::String>,
    index: k::Term<Int>,
    character: k::Term<Int>,
    previous_lower: k::Term<Bool>,
    separator: k::Term<Bool>,
    output: k::Term<string::String>,
) -> k::Term<string::String>;

k::equations! {
    for AppendComponentCharacter;
    #[k::requires(character >= 65 && character <= 90)]
    upper_character: (source, index, character, previous_lower, separator, output) =>
        ComponentNameFrom(source, index, false, false,
            string::concat(WithSeparator(output, previous_lower || separator), string::chr(character + 32)));
    #[k::requires(character >= 97 && character <= 122)]
    lower_character: (source, index, character, _, separator, output) =>
        ComponentNameFrom(source, index, true, false,
            string::concat(WithSeparator(output, separator), string::chr(character)));
    #[k::requires(character >= 48 && character <= 57)]
    digit_character: (source, index, character, _, _, output) =>
        ComponentNameFrom(source, index, false, false,
            string::concat(DigitPrefix(output), string::chr(character)));
    hyphen_character: (source, index, 45, _, _, output) =>
        ComponentNameFrom(source, index, false, string::ne(output, ""), output);
    colon_character: (source, index, 58, _, _, output) =>
        ComponentNameFrom(source, index, false, string::ne(output, ""), output);
    underscore_character: (source, index, 95, _, _, output) =>
        ComponentNameFrom(source, index, false, string::ne(output, ""), output);
    #[k::equation(owise)]
    other_character: (source, index, _, _, separator, output) =>
        ComponentNameFrom(source, index, false, separator, output);
}

#[k::function(total, internal)]
pub fn WithSeparator(
    output: k::Term<string::String>,
    separator: k::Term<Bool>,
) -> k::Term<string::String> {
    if separator {
        string::concat(output, "-")
    } else {
        output
    }
}

#[k::function(total, internal)]
pub fn DigitPrefix(output: k::Term<string::String>) -> k::Term<string::String> {
    if string::eq(output, "") { "x" } else { output }
}
