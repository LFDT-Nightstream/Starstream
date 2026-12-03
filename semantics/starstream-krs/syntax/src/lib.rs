//! Starstream source grammar and literal tokens supported by the frontend.

use k::builtin::{Bool, Id, Int, string};

pub mod abi;
pub mod aggregate;
pub mod effects;
pub mod imports;
pub mod module_graph;
pub mod pattern;
pub mod test;
pub mod token;
pub mod utxo;
use abi::YieldAbis;

k::sorts! {
    SourceProgram;
    SourceIdentifier;
    impl SourceIdentifier for Id, utxo::MainKeyword, test::TestKeyword, token::TokenKeyword,
        token::MintKeyword, token::BurnKeyword, token::IndexedKeyword;
    ScopedName;
    QualifiedName: ScopedName + SourceExpr + BindingPattern + ScalarPattern;
    impl ScopedName for SourceIdentifier;
    PrimitiveType;
    IntegerType: PrimitiveType;
    SourceDeclaration: SourceProgram;
    Parameters;
    TypeAnnotation: AnnotationElements;
    AnnotationElements;
    OpenGenericElements;
    impl TypeAnnotation for PrimitiveType;
    Body;
    ConditionalExpr: BlockBodiedExpr;
    BlockBodiedExpr: SourceExpr;
    BracedBlock: BlockBodiedExpr;
    MatchExpr: BlockBodiedExpr;
    ElseBranches;
    MatchArms;
    MatchArm: MatchArms;
    ScalarPattern;
    ScalarLiteral: ScalarPattern;
    UnitExpr: SourceExpr + ScalarLiteral + BindingPattern + TypeAnnotation;
    TupleExpr: SourceExpr;
    TupleBindingMode;
    TupleElements;
    BindingPattern: BindingElements;
    TuplePattern: pattern::StructuredBindingPattern;
    BindingElements;
    impl ScalarPattern for SourceIdentifier;
    impl ScalarLiteral for Int, RadixInteger, Bool;
    impl BindingPattern for SourceIdentifier, Int, RadixInteger, Bool;
    SourceExpr: Body + TupleElements + Arguments;
    Arguments;
    GroupedExpr: SourceExpr;
    impl SourceExpr for Int;
    impl SourceExpr for RadixInteger;
    impl SourceExpr for Bool;
    impl SourceExpr for SourceIdentifier;
}

#[k::constructors(sort = QualifiedName, result = k::KResult)]
#[k::precedence(right(Qualified))]
pub enum Scope {
    #[k::syntax("{prefix}::{rest}")]
    Qualified {
        prefix: SourceIdentifier,
        rest: ScopedName,
    },
}

#[k::constructors(sort = SourceIdentifier, result = k::KResult)]
pub enum ContextualIdentifier {
    #[k::syntax("script")]
    ScriptIdentifier(),
    #[k::syntax("contract")]
    ContractIdentifier(),
    #[k::syntax("event")]
    EventIdentifier(),
    #[k::syntax("effect")]
    EffectIdentifier(),
    #[k::syntax("storage")]
    StorageIdentifier(),
    #[k::syntax("impl")]
    ImplIdentifier(),
    #[k::syntax("utxo")]
    UtxoIdentifier(),
    #[k::syntax("bool")]
    BoolIdentifier(),
    #[k::syntax("i8")]
    I8Identifier(),
    #[k::syntax("i16")]
    I16Identifier(),
    #[k::syntax("i32")]
    I32Identifier(),
    #[k::syntax("i64")]
    I64Identifier(),
    #[k::syntax("u8")]
    U8Identifier(),
    #[k::syntax("u16")]
    U16Identifier(),
    #[k::syntax("u32")]
    U32Identifier(),
    #[k::syntax("u64")]
    U64Identifier(),
}

#[k::token(regex = r"0x[0-9A-Fa-f]+|0o[0-7]+|0b[01]+")]
pub struct RadixInteger(pub String);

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
#[k::precedence((Empty) > right(More))]
pub enum SourceDeclarations {
    #[k::syntax("#emptyProgram", internal)]
    Empty(),
    #[k::syntax("{head} {rest}")]
    More {
        head: SourceDeclaration,
        rest: SourceProgram,
    },
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum Declaration {
    #[k::syntax("fn {name}({parameters}) -> {ty} {{ {body} }}")]
    FunctionWithPublicParameters {
        name: SourceIdentifier,
        parameters: utxo::PublicParameters,
        ty: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("fn {name}({parameters}) {{ {body} }}")]
    UnitFunctionWithPublicParameters {
        name: SourceIdentifier,
        parameters: utxo::PublicParameters,
        body: Body,
    },
    #[k::syntax("fn {name}({parameters}) -> {ty} {{ {body} }}")]
    Function {
        name: SourceIdentifier,
        parameters: Parameters,
        ty: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("fn {name}() -> {ty} {{ {body} }}")]
    FunctionWithoutParameters {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("fn {name}({parameters}) {{ {body} }}")]
    UnitFunction {
        name: SourceIdentifier,
        parameters: Parameters,
        body: Body,
    },
    #[k::syntax("fn {name}() {{ {body} }}")]
    UnitFunctionWithoutParameters { name: SourceIdentifier, body: Body },
    #[k::syntax("fn {name}() {{}}")]
    EmptyFunction { name: SourceIdentifier },
    #[k::syntax("fn {name}({parameters}) {{}}")]
    EmptyFunctionWithParameters {
        name: SourceIdentifier,
        parameters: utxo::UtxoParameters,
    },
    #[k::syntax("fn {name}() -> {ty} {{}}")]
    EmptyFunctionWithResult {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
    #[k::syntax("fn {name}({parameters}) -> {ty} {{}}")]
    EmptyFunctionWithParametersAndResult {
        name: SourceIdentifier,
        parameters: utxo::UtxoParameters,
        ty: TypeAnnotation,
    },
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
    #[k::syntax("script fn {name}() {{}}")]
    EmptyScript { name: SourceIdentifier },
    #[k::syntax("script fn {name}({parameters}) {{}}")]
    EmptyScriptWithParameters {
        name: SourceIdentifier,
        parameters: utxo::UtxoParameters,
    },
    #[k::syntax("script fn {name}() -> {ty} {{}}")]
    EmptyScriptWithResult {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
    #[k::syntax("script fn {name}({parameters}) -> {ty} {{}}")]
    EmptyScriptWithParametersAndResult {
        name: SourceIdentifier,
        parameters: utxo::UtxoParameters,
        ty: TypeAnnotation,
    },
    #[k::syntax("script fn {name}({parameters}) -> {ty} {{ {body} }}")]
    ScriptWithPublicParameters {
        name: SourceIdentifier,
        parameters: utxo::PublicParameters,
        ty: TypeAnnotation,
        body: Body,
    },
    #[k::syntax("script fn {name}({parameters}) {{ {body} }}")]
    UnitScriptWithPublicParameters {
        name: SourceIdentifier,
        parameters: utxo::PublicParameters,
        body: Body,
    },
}

#[k::constructors(sort = Parameters, result = k::KResult)]
#[k::precedence((Last, TrailingParameter) > right(More))]
pub enum FormalParameters {
    #[k::syntax("{name}: {ty}")]
    Last {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
    #[k::syntax("{name}: {ty},")]
    TrailingParameter {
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
#[k::precedence((While, DiscardLast, LetLast, LetMutableLast, LetTypedLast, LetMutableTypedLast, LetDestructureLast, LetPublicProductLast, LetPublicMutableProductLast, LetAnnotatedProductLast, LetPublicLast, LetPublicMutableLast, LetPublicTypedLast, LetPublicMutableTypedLast, LetElseDestructureLast, AssignLast, BareYield, AbiYield, Resume, Return, ReturnUnit) > right (BlockExpressionThen, TryThen, WhileThen, Discard, Let, LetMutable, LetTyped, LetMutableTyped, LetDestructure, LetMutableProduct, LetPublicProduct, LetPublicMutableProduct, LetAnnotatedProduct, LetPublic, LetPublicMutable, LetPublicTyped, LetPublicMutableTyped, LetElse, LetElseTyped, LetElseDestructure, Assignment, BareYieldThen, AbiYieldThen, ReturnThen, ReturnUnitThen))]
pub enum Block {
    #[k::syntax("let {name} = {value}; {next}")]
    Let {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {name} = {value};")]
    LetLast {
        name: SourceIdentifier,
        value: SourceExpr,
    },
    #[k::syntax("let mut {name} = {value}; {next}")]
    LetMutable {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let mut {name} = {value};")]
    LetMutableLast {
        name: SourceIdentifier,
        value: SourceExpr,
    },
    #[k::syntax("let pub {name} = {value}; {next}")]
    LetPublic {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub {name} = {value};")]
    LetPublicLast {
        name: SourceIdentifier,
        value: SourceExpr,
    },
    #[k::syntax("let pub mut {name} = {value}; {next}")]
    LetPublicMutable {
        name: SourceIdentifier,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub mut {name} = {value};")]
    LetPublicMutableLast {
        name: SourceIdentifier,
        value: SourceExpr,
    },
    #[k::syntax("let {name}: {ty} = {value}; {next}")]
    LetTyped {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {name}: {ty} = {value};")]
    LetTypedLast {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
    },
    #[k::syntax("let mut {name}: {ty} = {value}; {next}")]
    LetMutableTyped {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let mut {name}: {ty} = {value};")]
    LetMutableTypedLast {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
    },
    #[k::syntax("let pub {name}: {ty} = {value}; {next}")]
    LetPublicTyped {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub {name}: {ty} = {value};")]
    LetPublicTypedLast {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
    },
    #[k::syntax("let pub mut {name}: {ty} = {value}; {next}")]
    LetPublicMutableTyped {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub mut {name}: {ty} = {value};")]
    LetPublicMutableTypedLast {
        name: SourceIdentifier,
        ty: TypeAnnotation,
        value: SourceExpr,
    },
    #[k::syntax("let {pattern} = {value}; {next}")]
    LetDestructure {
        pattern: pattern::StructuredBindingPattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {pattern} = {value};")]
    LetDestructureLast {
        pattern: pattern::StructuredBindingPattern,
        value: SourceExpr,
    },
    #[k::syntax("let mut {pattern} = {value}; {next}")]
    LetMutableProduct {
        pattern: TuplePattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub {pattern} = {value}; {next}")]
    LetPublicProduct {
        pattern: TuplePattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub {pattern} = {value};")]
    LetPublicProductLast {
        pattern: TuplePattern,
        value: SourceExpr,
    },
    #[k::syntax("let pub mut {pattern} = {value}; {next}")]
    LetPublicMutableProduct {
        pattern: TuplePattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub mut {pattern} = {value};")]
    LetPublicMutableProductLast {
        pattern: TuplePattern,
        value: SourceExpr,
    },
    #[k::syntax("{mode} {pattern}: {ty} = {value}; {next}")]
    LetAnnotatedProduct {
        mode: TupleBindingMode,
        pattern: TuplePattern,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("{mode} {pattern}: {ty} = {value};")]
    LetAnnotatedProductLast {
        mode: TupleBindingMode,
        pattern: TuplePattern,
        ty: TypeAnnotation,
        value: SourceExpr,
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
    #[k::syntax("let {pattern} = {value} else {{ {fallback} }};")]
    LetElseDestructureLast {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        fallback: Body,
    },
    #[k::syntax("let {pattern} = {value} else {{ {fallback} }}; {next}")]
    LetElseDestructure {
        pattern: pattern::DestructuringPattern,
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
    #[k::syntax("yield();", prefer)]
    BareYield(),
    #[k::syntax("yield(); {next}", prefer)]
    BareYieldThen { next: Body },
    #[k::syntax("yield({abis});", prefer)]
    AbiYield { abis: YieldAbis },
    #[k::syntax("yield({abis}); {next}", prefer)]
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
    #[k::syntax("{value} {next}", avoid)]
    BlockExpressionThen { value: BlockBodiedExpr, next: Body },
    #[k::syntax("{subject} {next}")]
    TryThen {
        subject: effects::TryStatement,
        next: Body,
    },
    #[k::syntax("while ({condition}) {body}")]
    While { condition: SourceExpr, body: BracedBlock },
    #[k::syntax("while ({condition}) {body} {next}")]
    WhileThen {
        condition: SourceExpr,
        body: BracedBlock,
        next: Body,
    },
}

#[k::constructors(sort = BracedBlock, result = k::KResult)]
pub enum BracedBlockSyntax {
    #[k::syntax("{{ {body} }}")]
    Block { body: Body },
    #[k::syntax("{{}}")]
    EmptyBlock(),
}

#[k::constructors(sort = MatchExpr, result = k::KResult)]
pub enum MatchSyntax {
    #[k::syntax("match {value} {{ {arms} }}")]
    Match { value: SourceExpr, arms: MatchArms },
    #[k::syntax("match {value} {{}}")]
    EmptyMatch { value: SourceExpr },
}

#[k::constructors(sort = ConditionalExpr, result = k::KResult)]
pub enum ConditionalSyntax {
    #[k::syntax("if ({condition}) {yes} {rest}")]
    Conditional {
        condition: SourceExpr,
        yes: BracedBlock,
        rest: ElseBranches,
    },
    #[k::syntax("if ({condition}) {yes}")]
    ConditionalWithoutElse { condition: SourceExpr, yes: BracedBlock },
    #[k::syntax("if {name} is {abi} {yes} {rest}")]
    ConditionalIs {
        name: SourceIdentifier,
        abi: SourceIdentifier,
        yes: BracedBlock,
        rest: ElseBranches,
    },
    #[k::syntax("if {name} is {abi} {yes}")]
    ConditionalIsWithoutElse {
        name: SourceIdentifier,
        abi: SourceIdentifier,
        yes: BracedBlock,
    },
}

#[k::constructors(sort = ElseBranches, result = k::KResult)]
#[k::precedence((Else, ElseIfWithoutElse, ElseIfIsWithoutElse) > right (ElseIf, ElseIfIs))]
pub enum Otherwise {
    #[k::syntax("else {body}")]
    Else { body: BracedBlock },
    #[k::syntax("else if ({condition}) {yes} {rest}")]
    ElseIf {
        condition: SourceExpr,
        yes: BracedBlock,
        rest: ElseBranches,
    },
    #[k::syntax("else if ({condition}) {yes}")]
    ElseIfWithoutElse { condition: SourceExpr, yes: BracedBlock },
    #[k::syntax("else if {name} is {abi} {yes} {rest}")]
    ElseIfIs {
        name: SourceIdentifier,
        abi: SourceIdentifier,
        yes: BracedBlock,
        rest: ElseBranches,
    },
    #[k::syntax("else if {name} is {abi} {yes}")]
    ElseIfIsWithoutElse {
        name: SourceIdentifier,
        abi: SourceIdentifier,
        yes: BracedBlock,
    },
}

#[k::constructors(sort = MatchArm, result = k::KResult)]
pub enum ArmSyntax {
    #[k::syntax("{pattern} => {body}")]
    Arm { pattern: ScalarPattern, body: BracedBlock },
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
#[k::precedence((RuntimeCall, QualifiedRuntimeCall, RuntimeCallWithArguments, Raise, RaiseNoArguments, Call, CallNoArguments, ConstructorCall, ConstructorCallNoArguments, QualifiedCall, QualifiedCallNoArguments, Emit, EmitNoArguments, QualifiedEmit, QualifiedEmitNoArguments, Error) > left (MethodCall, MethodCallNoArguments, FieldAccess) > (Negate, Not, Disclose) > left (Multiply, Divide, Remainder) > left (Add, Subtract) > left (ShiftLeft, ShiftRight) > left (BitAnd) > left (BitXor) > left (BitOr) > left (LessThan, LessEqual, GreaterThan, GreaterEqual) > left (Equal, NotEqual) > left (And) > left (Or))]
pub enum Expr {
    #[k::syntax("runtime {name}()")]
    RuntimeCall { name: SourceIdentifier },
    #[k::syntax("runtime {name}()")]
    QualifiedRuntimeCall { name: QualifiedName },
    #[k::syntax("runtime {name}({arguments})")]
    RuntimeCallWithArguments {
        name: ScopedName,
        arguments: Arguments,
    },
    #[k::syntax("raise {name}()")]
    RaiseNoArguments { name: ScopedName },
    #[k::syntax("raise {name}({arguments})")]
    Raise {
        name: ScopedName,
        arguments: Arguments,
    },
    #[k::syntax("{name}()")]
    CallNoArguments { name: SourceIdentifier },
    #[k::syntax("{name}({arguments})")]
    Call {
        name: SourceIdentifier,
        arguments: Arguments,
    },
    #[k::syntax("{utxo}::{name}()")]
    ConstructorCallNoArguments {
        utxo: SourceIdentifier,
        name: SourceIdentifier,
    },
    #[k::syntax("{utxo}::{name}({arguments})")]
    ConstructorCall {
        utxo: SourceIdentifier,
        name: SourceIdentifier,
        arguments: Arguments,
    },
    #[k::syntax("{prefix}::{rest}()")]
    QualifiedCallNoArguments {
        prefix: SourceIdentifier,
        rest: QualifiedName,
    },
    #[k::syntax("{prefix}::{rest}({arguments})")]
    QualifiedCall {
        prefix: SourceIdentifier,
        rest: QualifiedName,
        arguments: Arguments,
    },
    #[k::syntax("{receiver}.{name}()")]
    MethodCallNoArguments {
        receiver: SourceExpr,
        name: SourceIdentifier,
    },
    #[k::syntax("{receiver}.{name}({arguments})")]
    MethodCall {
        receiver: SourceExpr,
        name: SourceIdentifier,
        arguments: Arguments,
    },
    #[k::syntax("{receiver}.{name}")]
    FieldAccess {
        receiver: SourceExpr,
        name: SourceIdentifier,
    },
    #[k::syntax("emit {event}()")]
    EmitNoArguments { event: SourceIdentifier },
    #[k::syntax("emit {event}({arguments})")]
    Emit {
        event: SourceIdentifier,
        arguments: Arguments,
    },
    #[k::syntax("emit {event}()")]
    QualifiedEmitNoArguments { event: QualifiedName },
    #[k::syntax("emit {event}({arguments})")]
    QualifiedEmit {
        event: QualifiedName,
        arguments: Arguments,
    },
    #[k::syntax("error")]
    Error(),
    #[k::syntax("disclose({operand})")]
    Disclose { operand: SourceExpr },
    #[k::syntax("{lhs} == {rhs}")]
    Equal { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} != {rhs}")]
    NotEqual { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} < {rhs}")]
    LessThan { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} <= {rhs}")]
    LessEqual { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} > {rhs}")]
    GreaterThan { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} >= {rhs}")]
    GreaterEqual { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} && {rhs}")]
    And { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} || {rhs}")]
    Or { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} + {rhs}")]
    Add { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} - {rhs}")]
    Subtract { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} << {rhs}")]
    ShiftLeft { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} >> {rhs}")]
    ShiftRight { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} & {rhs}")]
    BitAnd { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} ^ {rhs}")]
    BitXor { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} | {rhs}")]
    BitOr { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} * {rhs}")]
    Multiply { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} / {rhs}")]
    Divide { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("{lhs} % {rhs}")]
    Remainder { lhs: SourceExpr, rhs: SourceExpr },
    #[k::syntax("- {operand}")]
    Negate { operand: SourceExpr },
    #[k::syntax("! {operand}")]
    Not { operand: SourceExpr },
}

#[k::constructors(sort = Arguments, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum ActualArguments {
    #[k::syntax("{value},")]
    Trailing { value: SourceExpr },
    #[k::syntax("{value}, {rest}")]
    More { value: SourceExpr, rest: Arguments },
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

#[k::constructors(sort = TupleBindingMode, result = k::KResult)]
pub enum TupleBinding {
    #[k::syntax("let")]
    PrivateTupleBinding(),
    #[k::syntax("let mut")]
    PrivateMutableTupleBinding(),
    #[k::syntax("let pub")]
    PublicTupleBinding(),
    #[k::syntax("let pub mut")]
    PublicMutableTupleBinding(),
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
    #[k::syntax("{name}", avoid)]
    Named { name: SourceIdentifier },
    #[k::syntax("{name}")]
    QualifiedType { name: QualifiedName },
    #[k::syntax("{name}<{arguments}>")]
    GenericType {
        name: ScopedName,
        arguments: AnnotationElements,
    },
    #[k::syntax("{name}<{open}>>")]
    NestedGenericType {
        name: ScopedName,
        open: OpenGenericElements,
    },
    #[k::syntax("{name}< >")]
    EmptyGenericType { name: ScopedName },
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

#[k::constructors(sort = OpenGenericElements, result = k::KResult)]
#[k::precedence((Tail) > right (More))]
pub enum OpenGenericItems {
    #[k::syntax("{name}<{arguments}")]
    Tail {
        name: ScopedName,
        arguments: AnnotationElements,
    },
    #[k::syntax("{element}, {rest}")]
    More {
        element: TypeAnnotation,
        rest: OpenGenericElements,
    },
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

#[cfg(syntax_mode = "snapshot_input")]
mod snapshot_input;
