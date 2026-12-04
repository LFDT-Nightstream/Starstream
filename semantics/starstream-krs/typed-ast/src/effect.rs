//! Checked effect identities, signatures, and handler clauses.

use crate::value_type::ValueType;
use crate::{TypedBody, TypedParameter};
use k::builtin::{Bool, Int, List, string};
use starstream_syntax::PrimitiveType;

k::sorts! {
    EffectIdentity;
    TypedHandler;
    CaptureSource;
}

#[k::constructors(sort = EffectIdentity, result = k::KResult, internal)]
pub enum EffectName {
    /// The normalized ABI and function names used by the component effect interface.
    #[k::symbol("checkedEffectIdentity")]
    #[k::syntax("#effectOfAbi({abi}, {name})")]
    Abi { abi: string::String, name: string::String },
    #[k::syntax("#effectOfWit({namespace}, {package}, {interface}, {name})")]
    Wit { namespace: string::String, package: string::String, interface: string::String, name: string::String },
}

/// Source of a scalar value or mutable lexical place in the enclosing activation.
#[k::constructors(sort = CaptureSource, result = k::KResult, internal)]
pub enum Capture {
    #[k::syntax("#captureLocal({slot}, {ty})")]
    Local { slot: Int, ty: PrimitiveType },
    #[k::syntax("#captureArgument({slot}, {ty})")]
    Argument { slot: Int, ty: PrimitiveType },
    #[k::syntax("#captureInheritedArgument({slot}, {ty})")]
    Inherited { slot: Int, ty: PrimitiveType },
    #[k::syntax("#captureLocalPlace({slot}, {ty})")]
    LocalPlace { slot: Int, ty: PrimitiveType },
    #[k::syntax("#captureInheritedPlace({slot}, {ty})")]
    InheritedPlace { slot: Int, ty: PrimitiveType },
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
    #[k::syntax("#typedCapturingHandlerClause({effect}, {parameters}, {result}, {captures}, {body})")]
    CapturingClause {
        effect: EffectIdentity,
        parameters: List<TypedParameter>,
        result: ValueType,
        captures: List<CaptureSource>,
        body: TypedBody,
    },
}

#[k::function(partial, internal)]
pub fn EffectFor(abi: k::Term<string::String>, name: k::Term<string::String>) -> k::Term<EffectIdentity> {
    EffectName::Abi(ComponentName(abi), ComponentName(name))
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
) -> k::Term<string::String> {
    if character >= 65 && character <= 90 {
        ComponentNameFrom(source, index, false, false,
            string::concat(WithSeparator(output, previous_lower || separator), string::chr(character + 32)))
    } else if character >= 97 && character <= 122 {
        ComponentNameFrom(source, index, true, false,
            string::concat(WithSeparator(output, separator), string::chr(character)))
    } else if character >= 48 && character <= 57 {
        ComponentNameFrom(source, index, false, false,
            string::concat(DigitPrefix(output), string::chr(character)))
    } else if character == 45 || character == 58 || character == 95 {
        ComponentNameFrom(source, index, false, string::ne(output, ""), output)
    } else {
        ComponentNameFrom(source, index, false, separator, output)
    }
}

#[k::function(total, internal)]
pub fn WithSeparator(output: k::Term<string::String>, separator: k::Term<Bool>) -> k::Term<string::String> {
    if separator { string::concat(output, "-") } else { output }
}

#[k::function(total, internal)]
pub fn DigitPrefix(output: k::Term<string::String>) -> k::Term<string::String> {
    if string::eq(output, "") { "x" } else { output }
}
