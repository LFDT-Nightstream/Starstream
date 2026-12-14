use miette::{Diagnostic, LabeledSpan};
use starstream_types::{Span, SpanExt};

/// High-level grammatical context tracked while parsing so errors read like
/// human explanations ("I ran into X while parsing Y") and can point back to
/// opening delimiters or headers.
#[derive(Debug, Clone)]
pub enum ParseContext {
    Program,
    Import {
        keyword_span: Span,
    },
    Function {
        name: Option<String>,
        keyword_span: Span,
    },
    ParameterList {
        owner: String,
        open_paren: Span,
    },
    StructDef {
        name: Option<String>,
        keyword_span: Span,
    },
    EnumDef {
        name: Option<String>,
        keyword_span: Span,
    },
    UtxoDef {
        name: Option<String>,
        keyword_span: Span,
    },
    TokenDef {
        name: Option<String>,
        keyword_span: Span,
    },
    StorageBlock {
        keyword_span: Span,
    },
    AbiDef {
        name: Option<String>,
        keyword_span: Span,
    },
    AbiImpl {
        abi_name: Option<String>,
        keyword_span: Span,
    },
    EventDef {
        name: Option<String>,
        keyword_span: Span,
    },
    EffectDef {
        name: Option<String>,
        keyword_span: Span,
    },
    AbiMethodDecl {
        name: Option<String>,
        keyword_span: Span,
    },
    TestDef {
        keyword_span: Span,
    },
    Block {
        open_brace: Span,
    },
    LetStatement {
        keyword_span: Span,
    },
    WhileStatement {
        keyword_span: Span,
    },
    TryWith {
        keyword_span: Span,
    },
    WithClause {
        keyword_span: Span,
    },
    IfExpr {
        keyword_span: Span,
    },
    MatchExpr {
        keyword_span: Span,
    },
    CallArgs {
        callee_name: Option<String>,
        open_paren: Span,
    },
    StructLiteral {
        name: String,
        open_brace: Span,
    },
    TupleOrGroup {
        open_paren: Span,
    },
    TypeAnnotation,
    Pattern,
}

impl ParseContext {
    /// Phrase describing what the parser was doing, e.g. `"while parsing function `foo`"`.
    #[must_use]
    pub fn in_phrase(&self) -> String {
        match self {
            Self::Program => "at the top level of the file".to_string(),
            Self::Import { .. } => "while parsing an `import` statement".to_string(),
            Self::Function {
                name: Some(name), ..
            } => format!("while parsing function `{name}`"),
            Self::Function { name: None, .. } => "while parsing a function definition".to_string(),
            Self::ParameterList { owner, .. } => {
                format!("while parsing the parameter list of {owner}")
            }
            Self::StructDef {
                name: Some(name), ..
            } => format!("while parsing `struct {name}`"),
            Self::StructDef { name: None, .. } => "while parsing a `struct` definition".to_string(),
            Self::EnumDef {
                name: Some(name), ..
            } => format!("while parsing `enum {name}`"),
            Self::EnumDef { name: None, .. } => "while parsing an `enum` definition".to_string(),
            Self::UtxoDef {
                name: Some(name), ..
            } => format!("while parsing `utxo {name}`"),
            Self::UtxoDef { name: None, .. } => "while parsing a `utxo` definition".to_string(),
            Self::TokenDef {
                name: Some(name), ..
            } => format!("while parsing `token {name}`"),
            Self::TokenDef { name: None, .. } => "while parsing a `token` definition".to_string(),
            Self::StorageBlock { .. } => "while parsing a `storage` block".to_string(),
            Self::AbiDef {
                name: Some(name), ..
            } => format!("while parsing `abi {name}`"),
            Self::AbiDef { name: None, .. } => "while parsing an `abi` definition".to_string(),
            Self::AbiImpl {
                abi_name: Some(name),
                ..
            } => format!("while parsing `impl {name}`"),
            Self::AbiImpl { abi_name: None, .. } => "while parsing an `impl` block".to_string(),
            Self::EventDef {
                name: Some(name), ..
            } => format!("while parsing `event {name}`"),
            Self::EventDef { name: None, .. } => "while parsing an `event` declaration".to_string(),
            Self::EffectDef {
                name: Some(name), ..
            } => format!("while parsing `effect {name}`"),
            Self::EffectDef { name: None, .. } => {
                "while parsing an `effect` declaration".to_string()
            }
            Self::AbiMethodDecl {
                name: Some(name), ..
            } => format!("while parsing ABI method `{name}`"),
            Self::AbiMethodDecl { name: None, .. } => {
                "while parsing an ABI method declaration".to_string()
            }
            Self::TestDef { .. } => "while parsing a `test` block".to_string(),
            Self::Block { .. } => "while parsing a `{ ... }` block".to_string(),
            Self::LetStatement { .. } => "while parsing a `let` binding".to_string(),
            Self::WhileStatement { .. } => "while parsing a `while` loop".to_string(),
            Self::TryWith { .. } => "while parsing a `try ... with` statement".to_string(),
            Self::WithClause { .. } => "while parsing a `with` effect handler".to_string(),
            Self::IfExpr { .. } => "while parsing an `if` expression".to_string(),
            Self::MatchExpr { .. } => "while parsing a `match` expression".to_string(),
            Self::CallArgs {
                callee_name: Some(name),
                ..
            } => format!("while parsing the arguments to `{name}`"),
            Self::CallArgs {
                callee_name: None, ..
            } => "while parsing call arguments".to_string(),
            Self::StructLiteral { name, .. } => format!("while parsing `{name} {{ ... }}`"),
            Self::TupleOrGroup { .. } => "while parsing a parenthesized expression".to_string(),
            Self::TypeAnnotation => "while parsing a type annotation".to_string(),
            Self::Pattern => "while parsing a pattern".to_string(),
        }
    }

    /// Optional secondary span pointing back to the opening token of this construct.
    #[must_use]
    pub fn anchor(&self) -> Option<(Span, String)> {
        match self {
            Self::Import { keyword_span } => Some((*keyword_span, "import started here".into())),
            Self::Function { keyword_span, .. } => {
                Some((*keyword_span, "function started here".into()))
            }
            Self::ParameterList { open_paren, .. } => {
                Some((*open_paren, "parameter list started here".into()))
            }
            Self::StructDef { keyword_span, .. } => {
                Some((*keyword_span, "`struct` started here".into()))
            }
            Self::EnumDef { keyword_span, .. } => {
                Some((*keyword_span, "`enum` started here".into()))
            }
            Self::UtxoDef { keyword_span, .. } => {
                Some((*keyword_span, "`utxo` started here".into()))
            }
            Self::TokenDef { keyword_span, .. } => {
                Some((*keyword_span, "`token` started here".into()))
            }
            Self::StorageBlock { keyword_span } => {
                Some((*keyword_span, "`storage` block started here".into()))
            }
            Self::AbiDef { keyword_span, .. } => Some((*keyword_span, "`abi` started here".into())),
            Self::AbiImpl { keyword_span, .. } => {
                Some((*keyword_span, "`impl` block started here".into()))
            }
            Self::EventDef { keyword_span, .. } => {
                Some((*keyword_span, "`event` started here".into()))
            }
            Self::EffectDef { keyword_span, .. } => {
                Some((*keyword_span, "`effect` started here".into()))
            }
            Self::AbiMethodDecl { keyword_span, .. } => {
                Some((*keyword_span, "method declaration started here".into()))
            }
            Self::TestDef { keyword_span } => {
                Some((*keyword_span, "`test` block started here".into()))
            }
            Self::Block { open_brace } => Some((*open_brace, "this block started here".into())),
            Self::LetStatement { keyword_span } => {
                Some((*keyword_span, "`let` binding started here".into()))
            }
            Self::WhileStatement { keyword_span } => {
                Some((*keyword_span, "`while` loop started here".into()))
            }
            Self::TryWith { keyword_span } => {
                Some((*keyword_span, "`try` statement started here".into()))
            }
            Self::WithClause { keyword_span } => {
                Some((*keyword_span, "`with` handler started here".into()))
            }
            Self::IfExpr { keyword_span } => {
                Some((*keyword_span, "`if` expression started here".into()))
            }
            Self::MatchExpr { keyword_span } => {
                Some((*keyword_span, "`match` expression started here".into()))
            }
            Self::CallArgs { open_paren, .. } => {
                Some((*open_paren, "argument list started here".into()))
            }
            Self::StructLiteral { open_brace, .. } => {
                Some((*open_brace, "struct literal started here".into()))
            }
            Self::TupleOrGroup { open_paren } => Some((*open_paren, "opening `(` is here".into())),
            Self::Program | Self::TypeAnnotation | Self::Pattern => None,
        }
    }
}

/// An Elm-inspired syntax error implementing [`miette::Diagnostic`].
#[derive(Debug, Clone)]
pub struct ParseError {
    pub message: String,
    pub span: Span,
    pub label: Option<String>,
    pub secondary: Vec<(Span, String)>,
    pub help: Option<String>,
}

impl ParseError {
    #[must_use]
    pub fn new(message: impl Into<String>, span: Span) -> Self {
        Self {
            message: message.into(),
            span,
            label: None,
            secondary: Vec::new(),
            help: None,
        }
    }

    #[must_use]
    pub fn with_label(mut self, label: impl Into<String>) -> Self {
        self.label = Some(label.into());
        self
    }

    #[must_use]
    pub fn with_secondary(mut self, span: Span, label: impl Into<String>) -> Self {
        if span != self.span {
            self.secondary.push((span, label.into()));
        }
        self
    }

    #[must_use]
    pub fn with_help(mut self, help: impl Into<String>) -> Self {
        self.help = Some(help.into());
        self
    }

    // ------------------------------------------------------------------------
    // Lexer error builders

    #[must_use]
    pub fn shebang_not_at_start(span: Span) -> Self {
        Self::new(
            "Shebang `#!` is only allowed at the very start of a file",
            span,
        )
        .with_label("found `#!` after leading whitespace or code")
        .with_help("Move this `#!...` line to byte 0 (line 1, column 1) of the file, or remove it.")
    }

    #[must_use]
    pub fn unterminated_shebang(span: Span) -> Self {
        Self::new("Shebang line must end with a newline", span)
            .with_label("missing newline at the end of `#!...`")
            .with_help("Add a newline (`\\n`) after the shebang line.")
    }

    #[must_use]
    pub fn unterminated_block_comment(open_span: Span) -> Self {
        Self::new(
            "I reached the end of the file inside an unclosed block comment",
            open_span,
        )
        .with_label("this `/*` comment was never closed")
        .with_help("Add a closing `*/` to end the block comment.")
    }

    #[must_use]
    pub fn unterminated_string(open_span: Span) -> Self {
        Self::new(
            "I reached the end of the file inside an unclosed string literal",
            open_span,
        )
        .with_label("this string starts here and has no closing `\"`")
        .with_help("Add a closing `\"` at the end of the string.")
    }

    #[must_use]
    pub fn invalid_escape(span: Span, ch: char) -> Self {
        Self::new(
            format!("I don't recognize the escape sequence `\\{ch}` in this string"),
            span,
        )
        .with_label("unknown escape sequence")
        .with_help("Supported string escapes are: `\\\\`, `\\\"`, `\\n`, `\\r`, and `\\t`.")
    }

    #[must_use]
    pub fn invalid_number(span: Span, message: impl Into<String>, help: impl Into<String>) -> Self {
        Self::new(message, span)
            .with_label("invalid integer literal")
            .with_help(help)
    }

    #[must_use]
    pub fn unexpected_char(span: Span, ch: char) -> Self {
        let err = Self::new(format!("I ran into an unexpected character `{ch}`"), span)
            .with_label("unexpected character");
        match ch {
            '\'' => err
                .with_help("Starstream strings use double quotes (`\"...\"`), not single quotes."),
            '~' => err.with_help(
                "Starstream does not have a `~` operator; use `!` for boolean negation.",
            ),
            '@' | '$' | '?' | '`' | '\\' => err.with_help(format!(
                "`{ch}` is not part of Starstream syntax. Remove it or check for a typo."
            )),
            _ => err,
        }
    }

    // ------------------------------------------------------------------------
    // Parser error builders

    #[must_use]
    pub fn unexpected_token(
        expected: &str,
        found_desc: &str,
        span: Span,
        context: Option<&ParseContext>,
    ) -> Self {
        let message = match context {
            Some(ctx) => format!("I ran into an unexpected {found_desc} {}", ctx.in_phrase()),
            None => format!("I ran into an unexpected {found_desc}"),
        };
        let mut err = Self::new(message, span).with_label(format!("expected {expected} here"));
        if let Some((anchor_span, anchor_label)) = context.and_then(ParseContext::anchor) {
            err = err.with_secondary(anchor_span, anchor_label);
        }
        err
    }

    #[must_use]
    pub fn unclosed_delimiter(
        open_span: Span,
        open_desc: &str,
        expected_close: &str,
        found_desc: &str,
        found_span: Span,
        context: Option<&ParseContext>,
    ) -> Self {
        let message = match context {
            Some(ctx) => format!(
                "I expected {expected_close} to close {open_desc} {}, but found {found_desc}",
                ctx.in_phrase()
            ),
            None => {
                format!("I expected {expected_close} to close {open_desc}, but found {found_desc}")
            }
        };
        Self::new(message, found_span)
            .with_label(format!("expected {expected_close} here"))
            .with_secondary(open_span, format!("unclosed {open_desc} started here"))
    }

    #[must_use]
    pub fn missing_semicolon(after_span: Span, found_desc: &str) -> Self {
        // Point right at the end of the previous token (zero-width or last char)
        let point = Span::from_offsets(after_span.context, after_span.end, after_span.end);
        Self::new(
            format!("I expected a `;` after this statement, but found {found_desc}"),
            point,
        )
        .with_label("expected `;` here")
        .with_help("Statements in Starstream end with a semicolon `;`.")
    }

    #[must_use]
    pub fn keyword_as_identifier(span: Span, kw: &str, context: Option<&ParseContext>) -> Self {
        let message = match context {
            Some(ctx) => format!(
                "The keyword `{kw}` cannot be used as an identifier {}",
                ctx.in_phrase()
            ),
            None => format!("The keyword `{kw}` cannot be used as an identifier"),
        };
        Self::new(message, span)
            .with_label(format!("`{kw}` is a reserved keyword"))
            .with_help(format!(
                "Choose a different name that isn't a reserved keyword (for example `{kw}_value`)."
            ))
    }

    #[must_use]
    pub fn underscore_as_identifier(span: Span, context: Option<&ParseContext>) -> Self {
        let message = match context {
            Some(ctx) => format!(
                "`_` is reserved as a wildcard and cannot be used as a name {}",
                ctx.in_phrase()
            ),
            None => "`_` is reserved as a wildcard and cannot be used as a name".to_string(),
        };
        Self::new(message, span)
            .with_label("`_` cannot be used as an identifier")
            .with_help(
                "Use `_` only to ignore a value in patterns or effect handlers. Names starting with `_` like `_x` or `_0` are valid identifiers.",
            )
    }

    #[must_use]
    pub fn empty_struct(name: &str, braces_span: Span) -> Self {
        Self::new(
            format!("`struct {name}` must have at least one field"),
            braces_span,
        )
        .with_label("empty struct body")
        .with_help(format!(
            "Starstream compiles structs to WIT records, which cannot be empty. Add at least one field, like: `struct {name} {{ value: i64 }}`"
        ))
    }

    #[must_use]
    pub fn empty_enum(name: &str, braces_span: Span) -> Self {
        Self::new(
            format!("`enum {name}` must have at least one variant"),
            braces_span,
        )
        .with_label("empty enum body")
        .with_help(format!(
            "Starstream compiles enums to WIT variants, which cannot be empty. Add at least one variant, like: `enum {name} {{ Value }}`"
        ))
    }

    #[must_use]
    pub fn empty_variant_payload(variant_name: &str, payload_span: Span, is_tuple: bool) -> Self {
        let delimiters = if is_tuple { "`()`" } else { "`{}`" };
        Self::new(
            format!("Enum variant `{variant_name}` cannot have an empty {delimiters} payload"),
            payload_span,
        )
        .with_label("empty variant payload")
        .with_help(format!(
            "Write a unit variant without {delimiters} instead: `{variant_name}`"
        ))
    }

    #[must_use]
    pub fn duplicate_storage_block(
        owner_kind: &str,
        owner_name: &str,
        first_span: Span,
        dup_span: Span,
    ) -> Self {
        Self::new(
            format!("`{owner_kind} {owner_name}` cannot have more than one `storage` block"),
            dup_span,
        )
        .with_label("duplicate `storage` block")
        .with_secondary(first_span, "first `storage` block defined here")
        .with_help("Combine all storage fields into a single `storage { ... }` block.")
    }

    #[must_use]
    pub fn event_param_missing_pub(event_name: &str, param_name: &str, param_span: Span) -> Self {
        Self::new(
            format!("Event `{event_name}` parameter `{param_name}` must be marked `pub`"),
            param_span,
        )
        .with_label(format!("missing `pub` before `{param_name}`"))
        .with_help(format!(
            "Event parameters are always public. Write `pub {param_name}: ...`."
        ))
    }

    #[must_use]
    pub fn invalid_call_target(callee_span: Span) -> Self {
        Self::new(
            "Only functions, constructors, and methods can be called directly",
            callee_span,
        )
        .with_label("this expression cannot be called")
        .with_help(
            "The target of a call must be a name (`foo(...)`, `Mod::foo(...)`) or a method/field access (`obj.method(...)`), optionally wrapped in parentheses.",
        )
    }

    #[must_use]
    pub fn match_struct_literal_hint(match_span: Span, field_span: Span) -> Self {
        Self::new(
            "I expected a match arm (`pattern => { ... }`), but this looks like a struct literal field",
            field_span,
        )
        .with_label("looks like `field: value`, not `pattern => { ... }`")
        .with_secondary(match_span, "while parsing this `match` expression")
        .with_help(
            "Struct literals in a `match` subject must be wrapped in parentheses so `{ ... }` starts the match arms: `match (MyStruct { x: 1 }) { ... }`",
        )
    }

    #[must_use]
    pub fn missing_condition_parens(keyword: &str, kw_span: Span, brace_span: Span) -> Self {
        let help = if keyword == "if" {
            "Wrap boolean conditions in parentheses: `if (condition) { ... }` (only `if x is MyAbi { ... }` omits parentheses)."
        } else {
            "Wrap `while` conditions in parentheses: `while (condition) { ... }`."
        };
        Self::new(
            format!("Conditions after `{keyword}` must be wrapped in parentheses"),
            brace_span,
        )
        .with_label("expected `(` before the condition")
        .with_secondary(kw_span, format!("`{keyword}` started here"))
        .with_help(help)
    }

    #[must_use]
    pub fn single_element_tuple(span: Span, kind: &str) -> Self {
        Self::new(
            format!("Single-element {kind} tuples are not supported"),
            span,
        )
        .with_label("a tuple must have at least two elements")
        .with_help(
            "Remove the trailing comma for a single value, or add a second element like `(a, b)`.",
        )
    }

    #[must_use]
    pub fn effect_handler_pattern_not_allowed(span: Span) -> Self {
        Self::new(
            "Effect handler parameters must be plain names or `_`, not patterns",
            span,
        )
        .with_label("expected a parameter name or `_` here")
        .with_help(
            "Bind the parameter to a name and match on it inside the handler body, e.g. `with Ask(arg) { match arg { ... } }`.",
        )
    }

    #[must_use]
    pub fn invalid_assignment_target(span: Span) -> Self {
        Self::new("Only a variable name can be assigned to with `=`", span)
            .with_label("cannot assign to this expression")
            .with_help(
                "Assign to a mutable variable or storage field by name, e.g. `count = count + 1;`.",
            )
    }

    #[must_use]
    pub fn unary_plus_not_supported(span: Span) -> Self {
        Self::new("Starstream does not have a unary `+` operator", span)
            .with_label("unexpected unary `+`")
            .with_help("Remove the leading `+`.")
    }

    #[must_use]
    pub fn abi_method_has_body(name: &str, brace_span: Span) -> Self {
        Self::new(
            format!("ABI method `{name}` cannot have a body"),
            brace_span,
        )
        .with_label("expected `;` instead of `{ ... }`")
        .with_help(format!(
            "ABI declarations only specify signatures. End the declaration with `;` and implement `{name}` inside a `utxo` or `token` `impl` block."
        ))
    }

    #[must_use]
    pub fn pub_fn_wrong_place(span: Span, where_desc: &str, help: &str) -> Self {
        Self::new(format!("`pub fn` is not allowed {where_desc}"), span)
            .with_label("unexpected `pub` modifier")
            .with_help(help)
    }

    #[must_use]
    pub fn mut_before_pub(span: Span) -> Self {
        Self::new("`pub` must come before `mut` in a `let` binding", span)
            .with_label("`pub` and `mut` are in the wrong order")
            .with_help("Write `let pub mut name = ...;` instead of `let mut pub name = ...;`.")
    }

    #[must_use]
    pub fn negative_pattern_literal(span: Span) -> Self {
        Self::new(
            "Negative integer literals are not supported in patterns",
            span,
        )
        .with_label("unexpected `-` in pattern")
        .with_help("Match using an `if` check instead, or match against non-negative literals.")
    }

    #[must_use]
    pub fn empty_generic_args(span: Span) -> Self {
        Self::new("Generic type argument list `<>` cannot be empty", span)
            .with_label("expected at least one type argument")
            .with_help("Remove `<>` or provide a type argument, like `Option<i64>`.")
    }
}

impl std::fmt::Display for ParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for ParseError {}

impl Diagnostic for ParseError {
    fn help(&self) -> Option<Box<dyn std::fmt::Display + '_>> {
        self.help
            .as_ref()
            .map(|help| Box::new(help.as_str()) as Box<dyn std::fmt::Display>)
    }

    fn labels(&self) -> Option<Box<dyn Iterator<Item = LabeledSpan> + '_>> {
        let mut labels = Vec::with_capacity(1 + self.secondary.len());
        let primary = match &self.label {
            Some(text) => {
                LabeledSpan::new_primary_with_span(Some(text.clone()), self.span.miette())
            }
            None => LabeledSpan::new_primary_with_span(None, self.span.miette()),
        };
        labels.push(primary);
        for (span, text) in &self.secondary {
            labels.push(span.secondary(text));
        }
        Some(Box::new(labels.into_iter()))
    }
}
