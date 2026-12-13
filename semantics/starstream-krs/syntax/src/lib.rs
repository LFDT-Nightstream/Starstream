//! Starstream source grammar and literal tokens supported by the frontend.

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
use k::builtin::{Bool, Id, Int};

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod abi;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod aggregate;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod effects;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod imports;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod module_graph;
#[cfg(syntax_mode = "ast_only")]
pub mod origin;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod pattern;
#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
pub mod quoted;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod radix;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod test;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod token;
#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub mod utxo;

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
pub use radix::{DigitValue, ReadRadix, ReadRadixDigits, ReadWithPrefix};

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
use abi::YieldAbis;
#[cfg(syntax_mode = "ast_only")]
pub use origin::LocatedSourceExpression;

#[cfg(not(syntax_mode = "isolated_comment"))]
k::sorts! {
    PrimitiveType;
    IntegerType: PrimitiveType;
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
k::sorts! {
    SourceProgram;
    SourceIdentifier;
    impl SourceIdentifier for Id, utxo::MainKeyword, test::TestKeyword, token::TokenKeyword,
        token::MintKeyword, token::BurnKeyword, token::IndexedKeyword;
    ScopedName;
    QualifiedName: ScopedName + SourceExpr + pattern::DestructuringPattern;
    impl ScopedName for SourceIdentifier;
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
    ScalarLiteral: ScalarPattern + LiteralBindingHead;
    LiteralBindingHead;
    UnitExpr: SourceExpr + ScalarLiteral + BindingPattern + TypeAnnotation;
    TupleExpr: SourceExpr;
    TupleBindingMode;
    ScalarBindingHead;
    impl ScalarBindingHead for SourceIdentifier;
    TupleBindingModifier;
    TupleElements;
    BindingPattern: BindingElements;
    TuplePattern: pattern::StructuredBindingPattern;
    BindingElements;
    impl ScalarPattern for SourceIdentifier;
    impl ScalarLiteral for Int, RadixInteger, Bool;
    impl BindingPattern for SourceIdentifier, Int, RadixInteger, Bool;
    SourceExpr: Body + TupleElements + Arguments;
    Arguments;
    PostfixArguments;
    GroupedExpr: SourceExpr;
    impl SourceExpr for Int;
    impl SourceExpr for RadixInteger;
    impl SourceExpr for Bool;
    impl SourceExpr for SourceIdentifier;
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = QualifiedName, result = k::KResult)]
#[k::precedence(right(Qualified))]
pub enum Scope {
    #[k::syntax("{prefix}::{rest}")]
    Qualified {
        prefix: SourceIdentifier,
        rest: ScopedName,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::token(regex = r"0x[0-9A-Fa-f]+|0o[0-7]+|0b[01]+")]
pub struct RadixInteger(pub String);

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = Body, result = k::KResult)]
#[k::precedence((BareYield, AbiYield, BareYieldThen, AbiYieldThen, Discard, DiscardLast) > (While, ParsedDiscardLast, LetLast, LetMutableLast, LetTypedLast, LetMutableTypedLast, LetDestructureLast, LetMutableProductLast, LetPublicProductLast, LetPublicMutableProductLast, LetAnnotatedProductLast, LetPublicLast, LetPublicMutableLast, LetPublicTypedLast, LetPublicMutableTypedLast, LetElseLast, LetElseTypedLast, LetElseDestructureLast, LetElseAnnotatedProductLast, LetElseModifiedProductLast, LetElseNameLast, LetLiteralLast, LetElseModifiedLiteralLast, AssignLast, Resume, Return, ReturnUnit) > right (BlockExpressionThen, TryThen, WhileThen, ParsedDiscard, Let, LetMutable, LetTyped, LetMutableTyped, LetDestructure, LetMutableProduct, LetPublicProduct, LetPublicMutableProduct, LetAnnotatedProduct, LetPublic, LetPublicMutable, LetPublicTyped, LetPublicMutableTyped, LetElse, LetElseTyped, LetElseDestructure, LetElseAnnotatedProduct, LetElseModifiedProduct, LetElseName, LetLiteral, LetElseModifiedLiteral, Assignment, ResumeThen, ReturnThen, ReturnUnitThen))]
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
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let {pattern} = {value};")]
    LetDestructureLast {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
    },
    #[k::syntax("let mut {pattern} = {value}; {next}")]
    LetMutableProduct {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let mut {pattern} = {value};")]
    LetMutableProductLast {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
    },
    #[k::syntax("let pub {pattern} = {value}; {next}")]
    LetPublicProduct {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub {pattern} = {value};")]
    LetPublicProductLast {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
    },
    #[k::syntax("let pub mut {pattern} = {value}; {next}")]
    LetPublicMutableProduct {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("let pub mut {pattern} = {value};")]
    LetPublicMutableProductLast {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
    },
    #[k::syntax("{mode} {pattern}: {ty} = {value}; {next}")]
    LetAnnotatedProduct {
        mode: TupleBindingMode,
        pattern: pattern::DestructuringPattern,
        ty: TypeAnnotation,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("{mode} {pattern}: {ty} = {value};")]
    LetAnnotatedProductLast {
        mode: TupleBindingMode,
        pattern: pattern::DestructuringPattern,
        ty: TypeAnnotation,
        value: SourceExpr,
    },
    // An initializer conditional takes its else before a binding fallback.
    #[k::syntax("let {pattern} = {value} else {fallback}; {next}", avoid)]
    LetElse {
        pattern: ScalarLiteral,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("let {pattern} = {value} else {fallback};", avoid)]
    LetElseLast {
        pattern: ScalarLiteral,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("let {pattern}: {ty} = {value} else {fallback}; {next}", avoid)]
    LetElseTyped {
        pattern: ScalarLiteral,
        ty: TypeAnnotation,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("let {pattern}: {ty} = {value} else {fallback};", avoid)]
    LetElseTypedLast {
        pattern: ScalarLiteral,
        ty: TypeAnnotation,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("let {pattern} = {value} else {fallback};", avoid)]
    LetElseDestructureLast {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("let {pattern} = {value} else {fallback}; {next}", avoid)]
    LetElseDestructure {
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("{mode} {pattern}: {ty} = {value} else {fallback}; {next}", avoid)]
    LetElseAnnotatedProduct {
        mode: TupleBindingMode,
        pattern: pattern::DestructuringPattern,
        ty: TypeAnnotation,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("{mode} {pattern}: {ty} = {value} else {fallback};", avoid)]
    LetElseAnnotatedProductLast {
        mode: TupleBindingMode,
        pattern: pattern::DestructuringPattern,
        ty: TypeAnnotation,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("let {modifier} {pattern} = {value} else {fallback}; {next}", avoid)]
    LetElseModifiedProduct {
        modifier: TupleBindingModifier,
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("let {modifier} {pattern} = {value} else {fallback};", avoid)]
    LetElseModifiedProductLast {
        modifier: TupleBindingModifier,
        pattern: pattern::DestructuringPattern,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("{mode} {binding} = {value} else {fallback}; {next}", avoid)]
    LetElseName {
        mode: TupleBindingMode,
        binding: ScalarBindingHead,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("{mode} {binding} = {value} else {fallback};", avoid)]
    LetElseNameLast {
        mode: TupleBindingMode,
        binding: ScalarBindingHead,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("{mode} {binding} = {value}; {next}")]
    LetLiteral {
        mode: TupleBindingMode,
        binding: LiteralBindingHead,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("{mode} {binding} = {value};")]
    LetLiteralLast {
        mode: TupleBindingMode,
        binding: LiteralBindingHead,
        value: SourceExpr,
    },
    #[k::syntax("let {modifier} {binding} = {value} else {fallback}; {next}", avoid)]
    LetElseModifiedLiteral {
        modifier: TupleBindingModifier,
        binding: LiteralBindingHead,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
    #[k::syntax("let {modifier} {binding} = {value} else {fallback};", avoid)]
    LetElseModifiedLiteralLast {
        modifier: TupleBindingModifier,
        binding: LiteralBindingHead,
        value: SourceExpr,
        fallback: BracedBlock,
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
    #[k::syntax("#bareYield", internal)]
    BareYield(),
    #[k::syntax("#bareYieldThen({next})", internal)]
    BareYieldThen { next: Body },
    #[k::syntax("#abiYield({abis})", internal)]
    AbiYield { abis: YieldAbis },
    #[k::syntax("#abiYieldThen({abis}, {next})", internal)]
    AbiYieldThen { abis: YieldAbis, next: Body },
    #[k::syntax("resume;")]
    Resume(),
    #[k::syntax("resume; {next}")]
    ResumeThen { next: Body },
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("{value}{terminator} {next}")]
    #[k::desugar]
    ParsedDiscard {
        value: SourceExpr,
        terminator: StatementTerminator,
        next: Body,
    },
    #[k::syntax("#discard({value}, {next})", internal)]
    Discard { value: SourceExpr, next: Body },
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("{value};")]
    #[k::desugar]
    ParsedDiscardLast { value: SourceExpr },
    #[k::syntax("#discardLast({value})", internal)]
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
    While {
        condition: SourceExpr,
        body: BracedBlock,
    },
    #[k::syntax("while ({condition}) {body} {next}")]
    WhileThen {
        condition: SourceExpr,
        body: BracedBlock,
        next: Body,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = BracedBlock, result = k::KResult)]
pub enum BracedBlockSyntax {
    #[k::syntax("{{ {body} }}")]
    Block { body: Body },
    #[k::syntax("{{}}")]
    EmptyBlock(),
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = MatchExpr, result = k::KResult)]
pub enum MatchSyntax {
    #[k::syntax("match {value} {{ {arms} }}")]
    Match { value: SourceExpr, arms: MatchArms },
    #[k::syntax("match {value} {{}}")]
    EmptyMatch { value: SourceExpr },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = ConditionalExpr, result = k::KResult)]
pub enum ConditionalSyntax {
    #[k::syntax("if ({condition}) {yes} {rest}")]
    Conditional {
        condition: SourceExpr,
        yes: BracedBlock,
        rest: ElseBranches,
    },
    #[k::syntax("if ({condition}) {yes}")]
    ConditionalWithoutElse {
        condition: SourceExpr,
        yes: BracedBlock,
    },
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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
    ElseIfWithoutElse {
        condition: SourceExpr,
        yes: BracedBlock,
    },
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = MatchArm, result = k::KResult)]
pub enum ArmSyntax {
    #[k::syntax("{pattern} => {body}")]
    Arm {
        pattern: ScalarPattern,
        body: BracedBlock,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = MatchArms, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum ArmsSyntax {
    #[k::syntax("{arm}, {rest}")]
    More { arm: MatchArm, rest: MatchArms },
    #[k::syntax("{arm},")]
    Trailing { arm: MatchArm },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = SourceExpr, result = k::KResult)]
#[k::precedence((MethodCall, MethodCallNoArguments, PostfixCall) > (RuntimeCall, QualifiedRuntimeCall, RuntimeCallWithArguments, Raise, RaiseNoArguments, Call, CallNoArguments, ConstructorCall, ConstructorCallNoArguments, QualifiedCall, QualifiedCallNoArguments, Emit, EmitNoArguments, QualifiedEmit, QualifiedEmitNoArguments, Error, Disclose) > left (ParsedPostfixCall, FieldAccess) > (Negate, Not) > left (Multiply, Divide, Remainder) > left (Add, Subtract) > left (ShiftLeft, ShiftRight) > left (BitAnd) > left (BitXor) > left (BitOr) > left (LessThan, LessEqual, GreaterThan, GreaterEqual) > left (Equal, NotEqual) > left (And) > left (Or))]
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
    #[k::syntax("{name}()", prefer)]
    CallNoArguments { name: SourceIdentifier },
    #[k::syntax("{name}({arguments})", prefer)]
    Call {
        name: SourceIdentifier,
        arguments: Arguments,
    },
    #[k::syntax("{utxo}::{name}()", prefer)]
    ConstructorCallNoArguments {
        utxo: SourceIdentifier,
        name: SourceIdentifier,
    },
    #[k::syntax("{utxo}::{name}({arguments})", prefer)]
    ConstructorCall {
        utxo: SourceIdentifier,
        name: SourceIdentifier,
        arguments: Arguments,
    },
    #[k::syntax("{prefix}::{rest}()", prefer)]
    QualifiedCallNoArguments {
        prefix: SourceIdentifier,
        rest: QualifiedName,
    },
    #[k::syntax("{prefix}::{rest}({arguments})", prefer)]
    QualifiedCall {
        prefix: SourceIdentifier,
        rest: QualifiedName,
        arguments: Arguments,
    },
    #[k::syntax("#methodCall0({receiver}, {name})", internal)]
    MethodCallNoArguments {
        receiver: SourceExpr,
        name: SourceIdentifier,
    },
    #[k::syntax("#methodCall({receiver}, {name}, {arguments})", internal)]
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
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("{callee}{arguments}")]
    #[k::desugar]
    ParsedPostfixCall {
        callee: SourceExpr,
        arguments: PostfixArguments,
    },
    #[k::syntax("#postfixCall({callee}, {arguments})", internal)]
    PostfixCall {
        callee: SourceExpr,
        arguments: PostfixArguments,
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = PostfixArguments, result = k::KResult)]
pub enum CallSuffix {
    #[k::syntax("()")]
    Empty(),
    #[k::syntax("({values})")]
    Positional { values: Arguments },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = Arguments, result = k::KResult)]
#[k::precedence((Trailing) > right (More))]
pub enum ActualArguments {
    #[k::syntax("{value},")]
    Trailing { value: SourceExpr },
    #[k::syntax("{value}, {rest}")]
    More { value: SourceExpr, rest: Arguments },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = GroupedExpr, result = k::KResult)]
pub enum Grouping {
    #[k::syntax("({value})")]
    Parentheses { value: SourceExpr },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = UnitExpr, result = k::KResult)]
pub enum UnitSyntax {
    #[k::syntax("()")]
    Unit(),
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = TupleExpr, result = k::KResult)]
pub enum TupleSyntax {
    #[k::syntax("({first}, {rest})")]
    Tuple {
        first: SourceExpr,
        rest: TupleElements,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = ScalarBindingHead, result = k::KResult)]
pub enum ScalarBinding {
    #[k::syntax("{name}: {ty}")]
    AnnotatedBindingName {
        name: SourceIdentifier,
        ty: TypeAnnotation,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = LiteralBindingHead, result = k::KResult)]
pub enum LiteralBinding {
    #[k::syntax("{pattern}: {ty}")]
    AnnotatedBindingLiteral {
        pattern: ScalarLiteral,
        ty: TypeAnnotation,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = TupleBindingModifier, result = k::KResult)]
pub enum TupleModifier {
    #[k::syntax("mut")]
    MutableTupleModifier(),
    #[k::syntax("pub")]
    PublicTupleModifier(),
    #[k::syntax("pub mut")]
    PublicMutableTupleModifier(),
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = TuplePattern, result = k::KResult)]
pub enum TuplePatternSyntax {
    #[k::syntax("({first}, {rest})")]
    Tuple {
        first: BindingPattern,
        rest: BindingElements,
    },
}

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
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

#[cfg(not(any(syntax_mode = "primitives", syntax_mode = "isolated_comment")))]
#[k::constructors(sort = OpenGenericElements, result = k::KResult)]
#[k::precedence((Tail, EmptyTail) > right (More))]
pub enum OpenGenericItems {
    #[k::syntax("{name}<")]
    EmptyTail { name: ScopedName },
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

#[cfg(not(syntax_mode = "isolated_comment"))]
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

#[cfg(not(syntax_mode = "isolated_comment"))]
#[k::constructors(sort = PrimitiveType, result = k::KResult)]
pub enum Type {
    #[k::syntax("bool")]
    Bool(),
}

#[cfg(syntax_mode = "parse")]
pub mod parse;

#[cfg(any(syntax_mode = "parse", syntax_mode = "isolated_comment"))]
mod source_layout;

#[cfg(syntax_mode = "isolated_comment")]
mod isolated_comment;

#[cfg(syntax_mode = "snapshot_input")]
mod snapshot_input;

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::function(total, internal)]
pub fn ElaboratePostfixCall(
    callee: k::Term<SourceExpr>,
    args: k::Term<PostfixArguments>,
) -> k::Term<SourceExpr>;

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::function(total, internal)]
pub fn ElaborateDiscard(value: k::Term<SourceExpr>, next: k::Term<Body>) -> k::Term<Body>;

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::function(total, internal)]
pub fn ElaborateDiscardLast(value: k::Term<SourceExpr>) -> k::Term<Body>;

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
k::sorts! {
    StatementTerminator;
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::constructors(sort = StatementTerminator, result = k::KResult)]
pub enum Semicolon {
    #[k::syntax(";")]
    Present(),
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::desugar]
fn elaborate_postfix_call(
    k::term![Expr::ParsedPostfixCall(callee, args)]: k::Term<SourceExpr>,
) -> k::Term<SourceExpr> {
    ElaboratePostfixCall(callee, args)
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::desugar]
fn elaborate_discard(
    k::term![Block::ParsedDiscard(value, _terminator, next)]: k::Term<Body>,
) -> k::Term<Body> {
    ElaborateDiscard(value, next)
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
#[k::desugar]
fn elaborate_discard_last(
    k::term![Block::ParsedDiscardLast(value)]: k::Term<Body>,
) -> k::Term<Body> {
    ElaborateDiscardLast(value)
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
k::equations! {
    for ElaboratePostfixCall;
    empty: (Expr::FieldAccess(receiver, name), CallSuffix::Empty()) =>
        Expr::MethodCallNoArguments(receiver, name);
    positional: (Expr::FieldAccess(receiver, name), CallSuffix::Positional(args)) =>
        Expr::MethodCall(receiver, name, args);
    #[k::equation(owise)]
    other_call: (callee, args) => Expr::PostfixCall(callee, args);
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
k::equations! {
    for ElaborateDiscard;
    bare_then: (abi::YieldExpression::YieldNoAbis(), next) => Block::BareYieldThen(next);
    abis_then: (abi::YieldExpression::YieldWithAbis(abis), next) => Block::AbiYieldThen(abis, next);
    #[k::equation(owise)]
    other_then: (value, next) => Block::Discard(value, next);
}

#[cfg(not(any(
    syntax_mode = "primitives",
    syntax_mode = "isolated_comment",
    syntax_mode = "ast_only"
)))]
k::equations! {
    for ElaborateDiscardLast;
    bare: (abi::YieldExpression::YieldNoAbis()) => Block::BareYield();
    abis: (abi::YieldExpression::YieldWithAbis(abis)) => Block::AbiYield(abis);
    #[k::equation(owise)]
    other_last: (value) => Block::DiscardLast(value);
}

#[cfg(syntax_mode = "parse")]
mod compact_assignment;
