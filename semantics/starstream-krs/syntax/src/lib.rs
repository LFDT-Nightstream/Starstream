//! Starstream source grammar and literal tokens supported by the frontend.

use k::builtin::{Bool, Id, Int, string};

pub mod abi;
pub mod imports;
pub mod module_graph;
pub mod utxo;
use abi::YieldAbis;

k::sorts! {
    SourceProgram;
    SourceIdentifier;
    impl SourceIdentifier for Id, utxo::MainKeyword;
    PrimitiveType;
    IntegerType: PrimitiveType;
    SourceDeclaration: SourceProgram;
    Parameters;
    TypeAnnotation: AnnotationElements;
    AnnotationElements;
    impl TypeAnnotation for PrimitiveType;
    Body;
    ElseBranches;
    MatchArms;
    MatchArm: MatchArms;
    ScalarPattern;
    ScalarLiteral: ScalarPattern;
    UnitExpr: SourceExpr + ScalarLiteral + BindingPattern + TypeAnnotation;
    TupleExpr: SourceExpr;
    TupleElements;
    BindingPattern: BindingElements;
    TuplePattern: BindingPattern;
    BindingElements;
    impl ScalarPattern for SourceIdentifier;
    impl ScalarLiteral for Int, RadixInteger, NegativeZero, Bool;
    impl BindingPattern for SourceIdentifier;
    SourceExpr: Body + TupleElements;
    GroupedExpr: SourceExpr;
    impl SourceExpr for Int;
    impl SourceExpr for RadixInteger;
    impl SourceExpr for NegativeZero;
    impl SourceExpr for Bool;
    impl SourceExpr for SourceIdentifier;
}

#[k::token(regex = r"-?(0x[0-9A-Fa-f]+|0o[0-7]+|0b[01]+)")]
pub struct RadixInteger(pub String);

// K's decimal Int token includes an optional sign and canonicalizes -0 to 0.
// Keep the source sign when the integer value cannot distinguish the spellings.
#[k::token(regex = r"-0+", prec = 3)]
pub struct NegativeZero(pub String);

#[k::function(total, internal, hook = "STRING.token2string")]
pub fn RadixTokenText(token: k::Term<RadixInteger>) -> k::Term<string::String>;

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

#[k::constructors(sort = SourceProgram, result = k::KResult)]
#[k::precedence(right(More))]
pub enum SourceDeclarations {
    #[k::syntax("{head} {rest}")]
    More {
        head: SourceDeclaration,
        rest: SourceProgram,
    },
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum Declaration {
    #[k::syntax("script fn {name}({parameters}) -> {ty} {{ {body} }}")]
    Script {
        name: SourceIdentifier,
        parameters: Parameters,
        ty: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("script fn {name}() -> {ty} {{ {body} }}")]
    ScriptWithoutParameters {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("script fn {name}({parameters}) {{ {body} }}")]
    UnitScript {
        name: SourceIdentifier,
        parameters: Parameters,
        body: Body,
    },
    #[k::syntax("script fn {name}() {{ {body} }}")]
    UnitScriptWithoutParameters { name: SourceIdentifier, body: Body },
}

#[k::constructors(sort = Parameters, result = k::KResult)]
#[k::precedence((Last, More))]
pub enum FormalParameters {
    #[k::syntax("{name}: {ty}")]
    Last {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
    #[k::syntax("{name}: {ty}, {rest}")]
    More {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        rest: Parameters,
    },
}

#[k::constructors(sort = Body, result = k::KResult)]
#[k::precedence((Conditional, Match, Nested, DiscardLast, AssignLast, BareYield, AbiYield, Resume, Return, ReturnUnit) > right (Discard, Let, LetMutable, LetTyped, LetMutableTyped, LetProduct, LetMutableProduct, LetElse, LetElseTyped, Assignment, BareYieldThen, AbiYieldThen, ReturnThen, ReturnUnitThen))]
pub enum Block {
    #[k::syntax("let {name} = {value}; {next}")]
    Let {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let mut {name} = {value}; {next}")]
    LetMutable {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {name}: {ty} = {value}; {next}")]
    LetTyped {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let mut {name}: {ty} = {value}; {next}")]
    LetMutableTyped {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {pattern} = {value}; {next}")]
    LetProduct {
        pattern: TuplePattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let mut {pattern} = {value}; {next}")]
    LetMutableProduct {
        pattern: TuplePattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {pattern} = {value} else {{ {fallback} }}; {next}")]
    LetElse {
        pattern: ScalarLiteral,
        value: SourceExpr,
        fallback: Body,
        next: Body,
    },
    #[k::syntax("let {pattern}: {ty} = {value} else {{ {fallback} }}; {next}")]
    LetElseTyped {
        pattern: ScalarLiteral,
        ty: TypeAnnotation,
        value: SourceExpr,
        fallback: Body,
        next: Body,
    },
    #[k::syntax("{name} = {value}; {next}")]
    Assignment {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("{name} = {value};")]
    AssignLast {
        name: SourceIdentifier,
        value: SourceExpr,
    },
    #[k::syntax("yield();")]
    BareYield(),
    #[k::syntax("yield(); {next}")]
    BareYieldThen { next: Body },
    #[k::syntax("yield({abis});")]
    AbiYield { abis: YieldAbis },
    #[k::syntax("yield({abis}); {next}")]
    AbiYieldThen { abis: YieldAbis, next: Body },
    #[k::syntax("resume;")]
    Resume(),
    #[k::syntax("{value}; {next}")]
    Discard { value: SourceExpr, next: Body },
    #[k::syntax("{value};")]
    DiscardLast { value: SourceExpr },
    #[k::syntax("return {value};")]
    Return { value: SourceExpr },
    #[k::syntax("return {value}; {rest}")]
    ReturnThen { value: SourceExpr, rest: Body },
    #[k::syntax("return;")]
    ReturnUnit(),
    #[k::syntax("return; {rest}")]
    ReturnUnitThen { rest: Body },
    #[k::syntax("{{ {body} }}")]
    Nested { body: Body },
    #[k::syntax("if ({condition}) {{ {yes} }} {rest}")]
    Conditional {
        condition: SourceExpr,
        yes: Body,
        rest: ElseBranches,
    },
    #[k::syntax("match {value} {{ {arms} }}")]
    Match { value: SourceExpr, arms: MatchArms },
}

#[k::constructors(sort = ElseBranches, result = k::KResult)]
#[k::precedence((Else) > right (ElseIf))]
pub enum Otherwise {
    #[k::syntax("else {{ {body} }}")]
    Else { body: Body },
    #[k::syntax("else if ({condition}) {{ {yes} }} {rest}")]
    ElseIf {
        condition: SourceExpr,
        yes: Body,
        rest: ElseBranches,
    },
}

#[k::constructors(sort = MatchArm, result = k::KResult)]
pub enum ArmSyntax {
    #[k::syntax("{pattern} => {{ {body} }}")]
    Arm { pattern: ScalarPattern, body: Body },
}

#[k::constructors(sort = MatchArms, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum ArmsSyntax {
    #[k::syntax("{arm}, {rest}")]
    More { arm: MatchArm, rest: MatchArms },
    #[k::syntax("{arm},")]
    Trailing { arm: MatchArm },
}

#[k::constructors(sort = SourceExpr, result = k::KResult)]
#[k::precedence((Negate, Disclose) > left (Multiply, Divide, Remainder) > left (Add, Subtract) > left (Equal))]
pub enum Expr {
    #[k::syntax("runtime {name}()")]
    RuntimeCall { name: SourceIdentifier },
    #[k::syntax("{name}()")]
    CallNoArguments { name: SourceIdentifier },
    #[k::syntax("disclose({operand})")]
    Disclose { operand: SourceExpr },
    #[k::syntax("{lhs} == {rhs}")]
    Equal { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} + {rhs}")]
    Add { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} - {rhs}")]
    Subtract { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} * {rhs}")]
    Multiply { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} / {rhs}")]
    Divide { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} % {rhs}")]
    Remainder { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("- {operand}")]
    Negate { operand: SourceExpr },
}

#[k::constructors(sort = GroupedExpr, result = k::KResult)]
pub enum Grouping {
    #[k::syntax("({value})")]
    Parentheses { value: SourceExpr },
}

#[k::constructors(sort = UnitExpr, result = k::KResult)]
pub enum UnitSyntax {
    #[k::syntax("()")]
    Unit(),
}

#[k::constructors(sort = TupleExpr, result = k::KResult)]
pub enum TupleSyntax {
    #[k::syntax("({first}, {rest})")]
    Tuple {
        first: SourceExpr,
        rest: TupleElements,
    },
}

#[k::constructors(sort = TupleElements, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum TupleItems {
    #[k::syntax("{element}, {rest}")]
    More {
        element: SourceExpr,
        rest: TupleElements,
    },
    #[k::syntax("{element},")]
    Trailing { element: SourceExpr },
}

#[k::constructors(sort = TuplePattern, result = k::KResult)]
pub enum TuplePatternSyntax {
    #[k::syntax("({first}, {rest})")]
    Tuple {
        first: BindingPattern,
        rest: BindingElements,
    },
}

#[k::constructors(sort = BindingElements, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum BindingItems {
    #[k::syntax("{element}, {rest}")]
    More {
        element: BindingPattern,
        rest: BindingElements,
    },
    #[k::syntax("{element},")]
    Trailing { element: BindingPattern },
}

#[k::constructors(sort = TypeAnnotation, result = k::KResult)]
pub enum Annotation {
    #[k::syntax("({first}, {rest})")]
    Tuple {
        first: TypeAnnotation,
        rest: AnnotationElements,
    },
}

#[k::constructors(sort = AnnotationElements, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum AnnotationItems {
    #[k::syntax("{element}, {rest}")]
    More {
        element: TypeAnnotation,
        rest: AnnotationElements,
    },
    #[k::syntax("{element},")]
    Trailing { element: TypeAnnotation },
}

#[k::constructors(sort = IntegerType, result = k::KResult)]
pub enum Integer {
    #[k::syntax("i8")]
    I8(),
    #[k::syntax("i16")]
    I16(),
    #[k::syntax("i32")]
    I32(),
    #[k::syntax("i64")]
    I64(),
    #[k::syntax("u8")]
    U8(),
    #[k::syntax("u16")]
    U16(),
    #[k::syntax("u32")]
    U32(),
    #[k::syntax("u64")]
    U64(),
}

#[k::constructors(sort = PrimitiveType, result = k::KResult)]
pub enum Type {
    #[k::syntax("bool")]
    Bool(),
}

#[cfg(syntax_mode = "parse")]
pub mod parse;
