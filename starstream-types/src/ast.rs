//! Abstract syntax tree for the pared-down Starstream DSL.

use std::ops::Range;

use serde::Serialize;

// ----------------------------------------------------------------------------
// Basics

/// Stable identifier for a module within a ModuleGraph.
#[derive(Copy, Clone, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub struct ModuleId(u32);

impl ModuleId {
    /// The entry file of a `ModuleGraph::from_entry` graph, which is always
    /// loaded first. Lets callers attribute errors to it even when building
    /// the graph fails. Also the module of a standalone parse and of
    /// [`DUMMY_SPAN`].
    pub const ENTRY: ModuleId = ModuleId(0);

    pub fn from_index(idx: usize) -> ModuleId {
        ModuleId(idx.try_into().expect("ModuleId overflow"))
    }

    pub fn index(self) -> usize {
        self.0 as usize
    }
}

impl std::fmt::Debug for ModuleId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Always put on one line, ignoring alternate formatting.
        write!(f, "ModuleId({})", self.0)
    }
}

/// A byte range within the source of one module. The module is the span's
/// context, so a span that points into another file stays tied to it.
#[derive(Copy, Clone, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub struct Span {
    pub start: usize,
    pub end: usize,
    pub context: ModuleId,
}

impl Span {
    #[must_use]
    pub const fn new(context: ModuleId, range: Range<usize>) -> Self {
        Self {
            start: range.start,
            end: range.end,
            context,
        }
    }

    #[must_use]
    pub const fn from_offsets(context: ModuleId, start: usize, end: usize) -> Self {
        Self {
            start,
            end,
            context,
        }
    }

    #[must_use]
    pub const fn start(self) -> usize {
        self.start
    }

    #[must_use]
    pub const fn end(self) -> usize {
        self.end
    }

    #[must_use]
    pub const fn len(self) -> usize {
        self.end.saturating_sub(self.start)
    }

    #[must_use]
    pub const fn is_empty(self) -> bool {
        self.start >= self.end
    }

    #[must_use]
    pub const fn into_range(self) -> Range<usize> {
        self.start..self.end
    }

    #[must_use]
    pub fn union(self, other: Self) -> Self {
        debug_assert_eq!(self.context, other.context);
        Self {
            start: self.start.min(other.start),
            end: self.end.max(other.end),
            context: self.context,
        }
    }
}

impl std::fmt::Debug for Span {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}..{}", self.start, self.end)
    }
}

impl std::fmt::Display for Span {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}..{}", self.start, self.end)
    }
}

pub const DUMMY_SPAN: Span = Span {
    start: 0,
    end: 0,
    context: ModuleId::ENTRY,
};

/// Create a span in the entry module from start and end offsets.
#[must_use]
pub const fn span(start: usize, end: usize) -> Span {
    Span::new(ModuleId::ENTRY, start..end)
}

fn span_or(first: Span, second: Span) -> Span {
    if first != DUMMY_SPAN { first } else { second }
}

/// AST node with a source span attached.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct Spanned<T> {
    pub node: T,
    #[serde(skip)]
    pub span: Span,
}

impl<T> Spanned<T> {
    pub fn new(node: T, span: Span) -> Self {
        Self { node, span }
    }

    /// Map the contained value while keeping the original span.
    pub fn map<U>(self, map: impl FnOnce(T) -> U) -> Spanned<U> {
        Spanned {
            node: map(self.node),
            span: self.span,
        }
    }

    pub fn none(node: T) -> Spanned<T> {
        Spanned {
            node,
            span: DUMMY_SPAN,
        }
    }
}

/// Identifier text with a source span attached.
#[derive(Clone, Debug, Serialize, Eq)]
pub struct Identifier {
    /// The text of the identifier.
    pub name: String,
    /// The span where it appeared in source. Excluded from comparisons.
    #[serde(skip)]
    pub span: Span,
}

impl Identifier {
    pub const DUMMY: &Identifier = &Identifier {
        name: String::new(),
        span: DUMMY_SPAN,
    };

    /// Construct an Identifier without an associated span.
    pub fn anon(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            span: DUMMY_SPAN,
        }
    }

    /// Construct an Identifier with an associated span.
    pub fn new(name: impl Into<String>, span: Span) -> Self {
        Self {
            name: name.into(),
            span,
        }
    }

    /// Get the identifier's text.
    #[must_use]
    pub fn as_str(&self) -> &str {
        &self.name
    }

    /// Get the identifier's source span if available, or `DUMMY_SPAN` if the identifier was hardcoded.
    #[must_use]
    pub fn span(&self) -> Span {
        self.span
    }

    /// Get the identifier's source span if available, or `default` if the identifier was hardcoded.
    #[must_use]
    pub fn span_or(&self, default: Span) -> Span {
        if self.span == DUMMY_SPAN {
            default
        } else {
            self.span
        }
    }

    /// Get the identifier's source span if available, or `None` if the identifier was hardcoded.
    #[must_use]
    pub fn opt_span(&self) -> Option<Span> {
        if self.span == DUMMY_SPAN {
            None
        } else {
            Some(self.span)
        }
    }
}

impl std::fmt::Display for Identifier {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.write_str(&self.name)
    }
}

impl std::cmp::PartialEq for Identifier {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
    }
}

impl std::cmp::PartialEq<&str> for Identifier {
    fn eq(&self, other: &&str) -> bool {
        self.name == *other
    }
}

impl std::hash::Hash for Identifier {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.name.hash(state);
    }
}

// ----------------------------------------------------------------------------
// Top-level definitions

#[derive(Clone, Debug, PartialEq)]
pub struct Comment(pub Span);

impl Comment {
    /// Extracts doc comments (lines starting with `///`) from a slice of comments.
    /// Consecutive `///` lines are joined with newlines. Returns None if no doc comments.
    #[must_use]
    pub fn extract_doc(comments: &[Comment], source: &str) -> Option<String> {
        let doc_lines: Vec<&str> = comments
            .iter()
            .filter_map(|c| {
                let text = source.get(c.0.start..c.0.end)?;
                if text.starts_with("///") {
                    // Strip "///" and optional leading space
                    let content = text.strip_prefix("///").unwrap_or("");
                    let content = content.strip_prefix(' ').unwrap_or(content);
                    Some(content)
                } else {
                    None
                }
            })
            .collect();

        if doc_lines.is_empty() {
            None
        } else {
            Some(doc_lines.join("\n"))
        }
    }
}

/// Entire program: a sequence of definitions.
#[derive(Default, Clone, Debug, Serialize, PartialEq)]
pub struct Program {
    #[serde(skip)]
    pub shebang: Option<Comment>,
    pub definitions: Vec<Spanned<Definition>>,
}

/// Top-level definition items.
#[allow(clippy::large_enum_variant)]
#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum Definition {
    /// `contract;`. Marks the file as a contract entry point.
    ///
    /// Formatter moves this to the top of the file if it's found elsewhere.
    Contract,
    /// `import`
    Import(ImportDef),
    /// `fn`
    Function(FunctionDef),
    /// `struct`
    Struct(StructDef),
    /// `enum`
    Enum(EnumDef),
    /// `utxo`
    Utxo(UtxoDef),
    /// `token`
    Token(TokenDef),
    /// `abi`
    Abi(AbiDef),
    /// `test`
    Test(TestDef),
}

/// `import { blockHeight } from starstream:std/cardano;`
/// `import context from starstream:std;`
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct ImportDef {
    pub items: ImportItems,
    pub from: ImportSource,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum ImportItems {
    /// `import { blockHeight, foo as bar } from ...;`
    Named(Vec<ImportNamedItem>),
    /// `import context from starstream:std;` — brings in a namespace alias.
    Namespace(Identifier),
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct ImportNamedItem {
    /// Original name in the interface.
    pub imported: Identifier,
    /// Local binding name (equals `imported` if no `as`).
    pub local: Identifier,
}

/// Where an `import` statement pulls items from.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum ImportSource {
    /// WIT-style source path: `namespace:package/interface`.
    Wit {
        /// e.g. `starstream`
        namespace: Identifier,
        /// e.g. `std`
        package: Identifier,
        /// e.g. `Some("cardano")` for `starstream:std/cardano`, `None` for `starstream:std`
        interface: Option<Identifier>,
    },
    /// Relative path to another `.star` file: `"./helpers/math.star"`.
    Path(StringLiteral),
}

impl std::fmt::Display for ImportSource {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ImportSource::Wit {
                namespace,
                package,
                interface: Some(interface),
            } => write!(f, "{namespace}:{package}/{interface}"),
            ImportSource::Wit {
                namespace,
                package,
                interface: None,
            } => write!(f, "{namespace}:{package}"),
            ImportSource::Path(import_path) => import_path.fmt(f),
        }
    }
}

/// A quoted string literal.
#[derive(Clone, Debug, Serialize)]
pub struct StringLiteral {
    /// The raw path text as written in the source (without surrounding quotes).
    pub value: String,
    /// Span of the literal including surrounding quotes.
    #[serde(skip)]
    pub span: Span,
}

impl PartialEq for StringLiteral {
    fn eq(&self, other: &Self) -> bool {
        self.value == other.value
    }
}

impl std::fmt::Display for StringLiteral {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use std::fmt::Write;
        f.write_char('"')?;
        for c in self.value.chars() {
            match c {
                '"' => f.write_str("\\\"")?,
                '\\' => f.write_str("\\\\")?,
                '\n' => f.write_str("\\n")?,
                '\r' => f.write_str("\\r")?,
                '\t' => f.write_str("\\t")?,
                c => f.write_char(c)?,
            }
        }
        f.write_char('"')?;
        Ok(())
    }
}

/// `fn` definition.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct FunctionDef {
    pub export: Option<FunctionExport>,
    pub name: Identifier,
    pub params: Vec<FunctionParam>,
    pub return_type: Option<TypeAnnotation>,
    pub body: Block,
}

impl FunctionDef {
    pub fn return_span(&self) -> Span {
        self.return_type.as_ref().map_or(self.name.span, |ret| {
            span_or(ret.name_span(), self.name.span)
        })
    }
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum FunctionExport {
    /// `script fn`
    Script,
    /// `utxo { main fn }`
    UtxoMain,
    /// `utxo { pub fn }` — exposed at every yield point.
    UtxoPublic,
    /// `token { mint fn }`
    TokenMint,
    /// `token { burn fn }`
    TokenBurn,
    /// `token { pub fn }`
    TokenPublic,
}

impl FunctionExport {
    pub fn keyword(&self) -> &'static str {
        match self {
            FunctionExport::Script => "script",
            FunctionExport::UtxoMain => "main",
            FunctionExport::UtxoPublic => "pub",
            FunctionExport::TokenMint => "mint",
            FunctionExport::TokenBurn => "burn",
            FunctionExport::TokenPublic => "pub",
        }
    }
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct FunctionParam {
    pub public: bool,
    pub name: Identifier,
    pub ty: TypeAnnotation,
}

/// `struct` definition.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct StructDef {
    pub name: Identifier,
    pub fields: Vec<StructField>,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct StructField {
    pub name: Identifier,
    pub ty: TypeAnnotation,
    /// The span covering the entire field.
    #[serde(skip)]
    pub span: Span,
}

/// `enum` definition.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct EnumDef {
    pub name: Identifier,
    pub variants: Vec<EnumVariant>,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct EnumVariant {
    pub name: Identifier,
    pub payload: EnumVariantPayload,
    /// The span covering the entire variant.
    #[serde(skip)]
    pub span: Span,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum EnumVariantPayload {
    Unit,
    Tuple(Vec<TypeAnnotation>),
    Struct(Vec<StructField>),
}

/// `utxo` definition.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct UtxoDef {
    pub name: Identifier,
    pub parts: Vec<UtxoPart>,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum UtxoPart {
    Storage(Vec<UtxoGlobal>),
    Function(Box<FunctionDef>),
    AbiImpl {
        abi: Identifier,
        parts: Vec<AbiImplPart>,
    },
}

pub type AbiImplPart = FunctionDef;

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct UtxoGlobal {
    pub name: Identifier,
    pub ty: TypeAnnotation,
}

/// `token` definition.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct TokenDef {
    pub name: Identifier,
    pub parts: Vec<TokenPart>,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum TokenPart {
    Storage(Vec<TokenGlobal>),
    Function(Box<FunctionDef>),
    AbiImpl {
        abi: Identifier,
        parts: Vec<AbiImplPart>,
    },
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct TokenGlobal {
    /// Whether the field carries the `indexed` modifier.
    pub indexed: bool,
    pub name: Identifier,
    pub ty: TypeAnnotation,
}

/// `abi` definition containing event and function declarations.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct AbiDef {
    pub name: Identifier,
    pub parts: Vec<AbiPart>,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum AbiPart {
    Event(EventDef),
    Effect(EffectDef),
    FnDecl(AbiMethodDecl),
}

impl AbiPart {
    pub fn span(&self) -> Span {
        match self {
            AbiPart::Event(e) => e.span,
            AbiPart::Effect(e) => e.span,
            AbiPart::FnDecl(m) => m.span,
        }
    }
}

/// Method declaration inside an `abi` block (signature only, no body).
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct AbiMethodDecl {
    pub name: Identifier,
    pub params: Vec<FunctionParam>,
    pub return_type: Option<TypeAnnotation>,
    /// The span covering the entire declaration from `fn` to `;`.
    #[serde(skip)]
    pub span: Span,
}

/// `event` declaration inside an `abi` block.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct EventDef {
    pub name: Identifier,
    pub params: Vec<FunctionParam>,
    /// The span covering the entire declaration from `event` to `;`.
    #[serde(skip)]
    pub span: Span,
}

/// Method declaration inside an `abi` block (signature only, no body).
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct EffectDef {
    pub name: Identifier,
    pub params: Vec<FunctionParam>,
    pub return_type: Option<TypeAnnotation>,
    /// The span covering the entire declaration from `fn` to `;`.
    #[serde(skip)]
    pub span: Span,
}

/// `test` block.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct TestDef {
    pub description: Option<StringLiteral>,
    pub body: Block,
}

// ----------------------------------------------------------------------------
// Type syntax

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum TypeAnnotation {
    /// A named type, optionally with generic arguments: `i64`, `Option<i64>`.
    Named {
        name: ScopedName,
        generics: Vec<TypeAnnotation>,
    },
    /// An anonymous tuple type: `(A, B)`. Always at least two elements;
    /// `()` is the unit type and `(A)` is not valid syntax.
    Tuple {
        items: Vec<TypeAnnotation>,
        #[serde(skip)]
        span: Span,
    },
}

impl TypeAnnotation {
    pub fn name_span(&self) -> Span {
        match self {
            TypeAnnotation::Named { name, .. } => scoped_name_span(name),
            TypeAnnotation::Tuple { span, .. } => *span,
        }
    }
}

impl From<Identifier> for TypeAnnotation {
    fn from(name: Identifier) -> Self {
        TypeAnnotation::Named {
            name: vec![name],
            generics: Default::default(),
        }
    }
}

// ----------------------------------------------------------------------------
// Statements

/// A new scope containing a group of statements and an optional trailing expression.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct Block {
    pub statements: Vec<Spanned<Statement>>,
    pub tail_expression: Option<Spanned<Expr>>,
    /// The span covering the entire block from `{` to `}`.
    #[serde(skip)]
    pub span: Span,
}

/// A statement that produces no value.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum Statement {
    VariableDeclaration {
        public: bool,
        mutable: bool,
        pattern: Pattern,
        ty: Option<TypeAnnotation>,
        value: Spanned<Expr>,
        else_branch: Option<Block>,
    },
    Assignment {
        target: Identifier,
        value: Spanned<Expr>,
    },
    While {
        condition: Spanned<Expr>,
        body: Block,
    },
    Expression(Spanned<Expr>),
    Return(Option<Spanned<Expr>>),
    Resume {
        /// The `resume` keyword. Statement spans run on through the whitespace
        /// after the `;`, so errors point here instead.
        #[serde(skip)]
        span: Span,
    },
    TryWith {
        subject: Block,
        effects: Vec<EffectHandler>,
    },
}

/// A single parameter in an effect handler: either a bound name (`x`) or an
/// ignored wildcard (`_`).
#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum EffectHandlerParam {
    Name(Identifier),
    Wildcard {
        #[serde(skip)]
        span: Span,
    },
}

impl EffectHandlerParam {
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            EffectHandlerParam::Name(ident) => ident.span,
            EffectHandlerParam::Wildcard { span } => *span,
        }
    }
}

/// A `with Name(Args) {...}` block.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct EffectHandler {
    pub effect: ScopedName,
    pub params: Vec<EffectHandlerParam>,
    pub body: Block,
}

// ----------------------------------------------------------------------------
// Expressions

/// The condition part of an `if` branch.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum IfCondition {
    /// A normal boolean expression: `if (expr) { ... }`
    Bool(Spanned<Expr>),
    /// A type-narrowing test: `if ident is AbiType { ... }`
    Is {
        name: Identifier,
        abi_name: Identifier,
    },
}

/// Identifiers separated by `::`. Non-empty.
pub type ScopedName = Vec<Identifier>;

pub fn scoped_name_span(name: &ScopedName) -> Span {
    name.iter().fold(DUMMY_SPAN, |s, i| {
        if s == DUMMY_SPAN {
            i.span
        } else if i.span == DUMMY_SPAN {
            s
        } else {
            s.union(i.span)
        }
    })
}

/// Expressions within parentheses and separated by commas.
pub type Arguments = Vec<Spanned<Expr>>;

/// An expression that evaluates to a value of a particular type.
#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum Expr {
    // Primary expressions ----------
    Grouping(Box<Spanned<Expr>>),
    ScopedName(ScopedName),
    Literal(Literal),
    /// An anonymous tuple: `(a, b)`. Always at least two elements;
    /// `()` is the unit literal and `(a)` is a grouping.
    Tuple(Vec<Spanned<Expr>>),
    StructConstructor {
        name: ScopedName,
        fields: Vec<StructFieldInitializer>,
    },
    /// Visibility-lifting expression: `disclose(expr)`
    Disclose {
        expr: Box<Spanned<Expr>>,
    },
    /// Event emission expression: `emit some_emit_fn(args...)`
    Emit {
        callee: Box<Spanned<Expr>>,
        args: Arguments,
    },
    /// Effectful call: `raise some_effect_fn(...)`
    Raise {
        callee: Box<Spanned<Expr>>,
        args: Arguments,
    },
    /// Runtime call: `runtime some_runtime_fn(...)`
    Runtime {
        callee: Box<Spanned<Expr>>,
        args: Arguments,
    },
    /// Error: `error`
    Error,
    // Control-flow primary expressions ----------
    /// `yield` and `yield(AbiName, ...)`
    Yield {
        /// Empty for bare `yield`, or list of abi names
        abis: Vec<Identifier>,
    },
    Block(Box<Block>),
    If {
        branches: Vec<(IfCondition, Block)>,
        else_branch: Option<Box<Block>>,
    },
    Match {
        scrutinee: Box<Spanned<Expr>>,
        arms: Vec<MatchArm>,
    },
    // Postfix expressions ----------
    Call {
        callee: Box<Spanned<Expr>>,
        args: Arguments,
    },
    FieldAccess {
        target: Box<Spanned<Expr>>,
        field: Identifier,
    },
    // Operators ----------
    Unary {
        op: UnaryOp,
        expr: Box<Spanned<Expr>>,
    },
    Binary {
        op: BinaryOp,
        left: Box<Spanned<Expr>>,
        right: Box<Spanned<Expr>>,
    },
}

impl Expr {
    pub fn name(&self) -> Option<&str> {
        match self {
            Expr::Grouping(inner) => inner.node.name(),
            Expr::ScopedName(name) => Some(name.last().unwrap().as_str()),
            Expr::FieldAccess { target: _, field } => Some(field.as_str()),
            _ => None,
        }
    }
}

impl From<Identifier> for Expr {
    fn from(value: Identifier) -> Self {
        Expr::ScopedName(vec![value])
    }
}

impl From<Identifier> for Spanned<Expr> {
    fn from(value: Identifier) -> Self {
        let span = value.span;
        Spanned::new(Expr::from(value), span)
    }
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum Literal {
    Integer(IntegerLiteral),
    Boolean(bool),
    Unit,
}

/// The radix an integer literal was written in, used to format it back in its
/// original notation.
#[derive(Copy, Clone, Debug, Serialize, PartialEq, Eq)]
pub enum IntegerRadix {
    Binary,
    Octal,
    Decimal,
    Hexadecimal,
}

impl IntegerRadix {
    /// The literal prefix that introduces this radix in source code.
    #[must_use]
    pub fn prefix(self) -> &'static str {
        match self {
            IntegerRadix::Binary => "0b",
            IntegerRadix::Octal => "0o",
            IntegerRadix::Decimal => "",
            IntegerRadix::Hexadecimal => "0x",
        }
    }

    /// The numeric base for digit parsing.
    #[must_use]
    pub fn base(self) -> u32 {
        match self {
            IntegerRadix::Binary => 2,
            IntegerRadix::Octal => 8,
            IntegerRadix::Decimal => 10,
            IntegerRadix::Hexadecimal => 16,
        }
    }
}

/// An integer literal kept as the digits written in the source plus their
/// radix, so the formatter can reproduce the original notation. The numeric
/// value is computed on demand where a phase needs it (type checking, codegen).
#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct IntegerLiteral {
    /// The digits exactly as written, without the radix prefix.
    pub digits: String,
    pub radix: IntegerRadix,
}

impl IntegerLiteral {
    pub fn new(digits: impl Into<String>, radix: IntegerRadix) -> Self {
        Self {
            digits: digits.into(),
            radix,
        }
    }

    /// The numeric value, or `None` if the digits overflow `i128`. Every
    /// supported integer type fits comfortably in `i128`, so `None` always
    /// means the literal is out of range.
    #[must_use]
    pub fn value(&self) -> Option<i128> {
        i128::from_str_radix(&self.digits, self.radix.base()).ok()
    }
}

impl From<i128> for IntegerLiteral {
    fn from(value: i128) -> Self {
        Self::new(value.to_string(), IntegerRadix::Decimal)
    }
}

impl std::fmt::Display for IntegerLiteral {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{}{}", self.radix.prefix(), self.digits)
    }
}

#[derive(Copy, Clone, Debug, Serialize, PartialEq, Eq)]
pub enum UnaryOp {
    Negate,
    Not,
}

impl UnaryOp {
    pub fn as_str(&self) -> &'static str {
        match self {
            UnaryOp::Negate => "-",
            UnaryOp::Not => "!",
        }
    }
}

#[derive(Copy, Clone, Debug, Serialize, PartialEq, Eq)]
pub enum BinaryOp {
    Multiply,
    Divide,
    Remainder,
    Add,
    Subtract,
    ShiftLeft,
    ShiftRight,
    BitAnd,
    BitXor,
    BitOr,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    Equal,
    NotEqual,
    And,
    Or,
}

impl BinaryOp {
    pub fn as_str(&self) -> &'static str {
        match self {
            BinaryOp::Multiply => "*",
            BinaryOp::Divide => "/",
            BinaryOp::Remainder => "%",
            BinaryOp::Add => "+",
            BinaryOp::Subtract => "-",
            BinaryOp::ShiftLeft => "<<",
            BinaryOp::ShiftRight => ">>",
            BinaryOp::BitAnd => "&",
            BinaryOp::BitXor => "^",
            BinaryOp::BitOr => "|",
            BinaryOp::Less => "<",
            BinaryOp::LessEqual => "<=",
            BinaryOp::Greater => ">",
            BinaryOp::GreaterEqual => ">=",
            BinaryOp::Equal => "==",
            BinaryOp::NotEqual => "!=",
            BinaryOp::And => "&&",
            BinaryOp::Or => "||",
        }
    }
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct StructFieldInitializer {
    pub name: Identifier,
    pub value: Spanned<Expr>,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct MatchArm {
    pub pattern: Pattern,
    pub body: Block,
    /// The span covering the entire match arm from pattern to end of body.
    #[serde(skip)]
    pub span: Span,
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub enum Pattern {
    /// A binding using a name. Might be a lone name that captures the matched
    /// value, or might be an `EnumName::UnitVariant` constant.
    Name(ScopedName),
    /// A wildcard pattern that matches anything but doesn't bind (e.g., `_`).
    Wildcard {
        #[serde(skip)]
        span: Span,
    },
    /// A literal pattern that matches a specific value (e.g., `0`, `true`).
    Literal {
        value: Literal,
        #[serde(skip)]
        span: Span,
    },
    Struct {
        name: ScopedName,
        fields: Vec<StructPatternField>,
    },
    Tuple {
        name: ScopedName,
        fields: Vec<Pattern>,
    },
    /// An anonymous tuple pattern: `(a, b)`. Always at least two elements.
    AnonTuple {
        fields: Vec<Pattern>,
        #[serde(skip)]
        span: Span,
    },
}

#[derive(Clone, Debug, Serialize, PartialEq)]
pub struct StructPatternField {
    pub name: Identifier,
    pub pattern: Box<Pattern>,
}

#[cfg(test)]
mod tests {
    use super::*;

    fn span(start: usize, end: usize) -> Span {
        Span::new(ModuleId::ENTRY, start..end)
    }

    #[test]
    fn extract_doc_single_line() {
        let source = "/// This is a doc comment";
        let comments = vec![Comment(span(0, source.len()))];
        let doc = Comment::extract_doc(&comments, source);
        assert_eq!(doc, Some("This is a doc comment".to_string()));
    }

    #[test]
    fn extract_doc_multiple_lines() {
        let source = "/// First line\n/// Second line\n";
        let comments = vec![
            Comment(span(0, 14)),  // "/// First line"
            Comment(span(15, 30)), // "/// Second line"
        ];
        let doc = Comment::extract_doc(&comments, source);
        assert_eq!(doc, Some("First line\nSecond line".to_string()));
    }

    #[test]
    fn extract_doc_no_doc_comments() {
        let source = "// Regular comment";
        let comments = vec![Comment(span(0, 18))];
        let doc = Comment::extract_doc(&comments, source);
        assert_eq!(doc, None);
    }

    #[test]
    fn extract_doc_mixed_comments() {
        let source = "// Regular\n/// Doc comment";
        let comments = vec![
            Comment(span(0, 10)),  // "// Regular"
            Comment(span(11, 26)), // "/// Doc comment"
        ];
        let doc = Comment::extract_doc(&comments, source);
        assert_eq!(doc, Some("Doc comment".to_string()));
    }

    #[test]
    fn extract_doc_no_space_after_slashes() {
        let source = "///No space";
        let comments = vec![Comment(span(0, 11))];
        let doc = Comment::extract_doc(&comments, source);
        assert_eq!(doc, Some("No space".to_string()));
    }
}
