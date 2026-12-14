mod definition;
mod error;
mod expression;
mod lexer;
mod pattern;
mod program;
mod statement;
#[cfg(test)]
mod tests;
mod token;
mod type_annotation;

pub use error::ParseError;

use starstream_types::{
    Comment, CommentMap, ModuleId, ScopedName, Span, StringLiteral,
    ast::{Identifier, Program},
};

use self::{
    error::ParseContext,
    token::{Token, TokenKind},
};

const MAX_ERRORS: usize = 25;

/// Output of parsing a Starstream source file.
pub struct ParseOutput {
    pub program: Option<Program>,
    pub errors: Vec<ParseError>,
    comments: Vec<Comment>,
}

impl ParseOutput {
    #[must_use]
    pub fn errors(&self) -> &[ParseError] {
        &self.errors
    }

    #[must_use]
    pub fn into_program(self) -> Option<Program> {
        self.program
    }

    #[must_use]
    pub fn program(&self) -> Option<&Program> {
        self.program.as_ref()
    }

    #[must_use]
    pub fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }

    #[must_use]
    pub fn into_output_errors(self) -> (Option<Program>, Vec<ParseError>) {
        (self.program, self.errors)
    }

    /// Get the [`CommentMap`] containing all comments from the source.
    #[must_use]
    pub fn comment_map(&self) -> CommentMap {
        CommentMap::from_comments(self.comments.clone())
    }
}

/// Parse a standalone program, such as a single open file. Its spans belong
/// to [`ModuleId::ENTRY`].
#[must_use]
pub fn parse_program(source: &str) -> ParseOutput {
    parse_module(source, ModuleId::ENTRY)
}

/// Parse the source of one module in a module graph, so every span records
/// that it points into `module`.
#[must_use]
pub fn parse_module(source: &str, module: ModuleId) -> ParseOutput {
    let lexed = lexer::lex(source, module);
    let mut parser = Parser::new(source, module, lexed.tokens, lexed.errors);
    let definitions = parser.parse_program_definitions();
    let program = if parser.errors.is_empty() {
        Some(Program {
            shebang: lexed.shebang,
            definitions,
        })
    } else {
        None
    };

    ParseOutput {
        program,
        errors: parser.errors,
        comments: lexed.comments,
    }
}

/// Hand-written recursive descent + Pratt parser with Elm-style context tracking.
pub(crate) struct Parser<'a> {
    pub(crate) source: &'a str,
    pub(crate) module: ModuleId,
    pub(crate) tokens: Vec<Token>,
    pub(crate) pos: usize,
    pub(crate) errors: Vec<ParseError>,
    pub(crate) context: Vec<ParseContext>,
    pub(crate) recovering: bool,
}

impl<'a> Parser<'a> {
    pub(crate) fn new(
        source: &'a str,
        module: ModuleId,
        tokens: Vec<Token>,
        errors: Vec<ParseError>,
    ) -> Self {
        Self {
            source,
            module,
            tokens,
            pos: 0,
            errors,
            context: Vec::new(),
            recovering: false,
        }
    }

    // ------------------------------------------------------------------------
    // Cursor & lookahead helpers

    #[inline]
    pub(crate) fn current(&self) -> Token {
        self.tokens
            .get(self.pos)
            .copied()
            .unwrap_or_else(|| *self.tokens.last().expect("lexer always emits Eof"))
    }

    #[inline]
    pub(crate) fn peek(&self) -> TokenKind {
        self.current().kind
    }

    #[inline]
    pub(crate) fn peek_nth(&self, offset: usize) -> TokenKind {
        self.tokens
            .get(self.pos + offset)
            .map_or(TokenKind::Eof, |t| t.kind)
    }

    #[inline]
    pub(crate) fn peek_span(&self) -> Span {
        self.current().span
    }

    #[inline]
    pub(crate) fn text_of(&self, span: Span) -> &'a str {
        &self.source[span.start..span.end]
    }

    #[inline]
    pub(crate) fn peek_text(&self) -> &'a str {
        self.text_of(self.peek_span())
    }

    #[inline]
    pub(crate) fn at(&self, kind: TokenKind) -> bool {
        self.peek() == kind
    }

    #[inline]
    pub(crate) fn at_eof(&self) -> bool {
        self.peek() == TokenKind::Eof
    }

    #[inline]
    pub(crate) fn at_contextual(&self, kw: &str) -> bool {
        self.peek() == TokenKind::Ident && self.peek_text() == kw
    }

    #[inline]
    pub(crate) fn prev_span(&self) -> Span {
        if self.pos > 0 {
            self.tokens[self.pos - 1].span
        } else {
            Span::from_offsets(self.module, 0, 0)
        }
    }

    #[inline]
    pub(crate) fn bump(&mut self) -> Token {
        let tok = self.current();
        if self.pos + 1 < self.tokens.len() {
            self.pos += 1;
        }
        tok
    }

    #[inline]
    pub(crate) fn eat(&mut self, kind: TokenKind) -> Option<Token> {
        if self.at(kind) {
            Some(self.bump())
        } else {
            None
        }
    }

    #[inline]
    pub(crate) fn eat_contextual(&mut self, kw: &str) -> Option<Token> {
        if self.at_contextual(kw) {
            Some(self.bump())
        } else {
            None
        }
    }

    pub(crate) fn span_from(&self, start: Span) -> Span {
        let end = self.prev_span();
        Span::from_offsets(self.module, start.start, end.end.max(start.end))
    }

    // ------------------------------------------------------------------------
    // Context & error reporting

    pub(crate) fn with_context<T>(
        &mut self,
        ctx: ParseContext,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        self.context.push(ctx);
        let result = f(self);
        self.context.pop();
        result
    }

    pub(crate) fn current_context(&self) -> Option<&ParseContext> {
        self.context.last()
    }

    pub(crate) fn update_context(&mut self, ctx: ParseContext) {
        if let Some(last) = self.context.last_mut() {
            *last = ctx;
        }
    }

    pub(crate) fn found_desc(&self) -> String {
        self.peek().describe_found(self.peek_text())
    }

    pub(crate) fn error(&mut self, err: ParseError) {
        if self.errors.len() >= MAX_ERRORS {
            return;
        }
        // Avoid duplicate diagnostics stacked on the exact same byte span during recovery.
        if self.recovering {
            return;
        }
        if let Some(last) = self.errors.last()
            && last.span == err.span
            && last.message == err.message
        {
            return;
        }
        self.errors.push(err);
    }

    pub(crate) fn error_unexpected(&mut self, expected: &str) {
        let found = self.found_desc();
        let span = self.peek_span();
        let err = ParseError::unexpected_token(expected, &found, span, self.current_context());
        self.error(err);
    }

    pub(crate) fn expect(&mut self, kind: TokenKind) -> Option<Token> {
        if self.at(kind) {
            Some(self.bump())
        } else {
            self.error_unexpected(kind.expected_label());
            None
        }
    }

    pub(crate) fn expect_closing(
        &mut self,
        open_span: Span,
        open_desc: &str,
        close: TokenKind,
    ) -> Option<Token> {
        if self.at(close) {
            Some(self.bump())
        } else {
            let found = self.found_desc();
            let span = self.peek_span();
            let err = ParseError::unclosed_delimiter(
                open_span,
                open_desc,
                close.expected_label(),
                &found,
                span,
                self.current_context(),
            );
            self.error(err);
            None
        }
    }

    pub(crate) fn expect_semicolon(&mut self) -> bool {
        if self.eat(TokenKind::Semi).is_some() {
            true
        } else {
            let found = self.found_desc();
            let prev = self.prev_span();
            self.error(ParseError::missing_semicolon(prev, &found));
            false
        }
    }

    /// Consume a closing `>` in a generic type argument list, splitting a `>>`
    /// (`TokenKind::Shr`) token in place when closing nested generics like
    /// `Option<Option<i64>>`.
    pub(crate) fn eat_closing_gt(&mut self) -> Option<Span> {
        match self.peek() {
            TokenKind::Gt => Some(self.bump().span),
            TokenKind::Shr => {
                let full = self.current().span;
                let first = Span::from_offsets(self.module, full.start, full.start + 1);
                let second = Span::from_offsets(self.module, full.start + 1, full.end);
                self.tokens[self.pos] = Token {
                    kind: TokenKind::Gt,
                    span: second,
                };
                Some(first)
            }
            _ => None,
        }
    }

    // ------------------------------------------------------------------------
    // Primitive syntactic elements

    pub(crate) fn expect_ident(&mut self) -> Option<Identifier> {
        match self.peek() {
            TokenKind::Ident => {
                let tok = self.bump();
                Some(Identifier::new(self.text_of(tok.span), tok.span))
            }
            TokenKind::Underscore => {
                let tok = self.bump();
                self.error(ParseError::underscore_as_identifier(
                    tok.span,
                    self.current_context(),
                ));
                None
            }
            kind if kind.is_keyword() => {
                let tok = self.current();
                let kw = self.text_of(tok.span);
                self.error(ParseError::keyword_as_identifier(
                    tok.span,
                    kw,
                    self.current_context(),
                ));
                None
            }
            _ => {
                self.error_unexpected("an identifier");
                None
            }
        }
    }

    pub(crate) fn parse_scoped_name(&mut self) -> Option<ScopedName> {
        let first = self.expect_ident()?;
        let mut parts = vec![first];
        while self.eat(TokenKind::ColonColon).is_some() {
            if let Some(next) = self.expect_ident() {
                parts.push(next);
            } else {
                break;
            }
        }
        Some(parts)
    }

    pub(crate) fn parse_string_literal(&mut self) -> Option<StringLiteral> {
        if self.at(TokenKind::String) {
            let tok = self.bump();
            let raw = self.text_of(tok.span);
            Some(StringLiteral {
                value: lexer::unescape_string(raw),
                span: tok.span,
            })
        } else {
            self.error_unexpected("a string literal");
            None
        }
    }

    // ------------------------------------------------------------------------
    // Error recovery synchronization helpers

    pub(crate) fn is_top_level_start(&self) -> bool {
        matches!(
            self.peek(),
            TokenKind::KwImport
                | TokenKind::KwFn
                | TokenKind::KwStruct
                | TokenKind::KwEnum
                | TokenKind::KwAbi
                | TokenKind::Eof
        ) || self.at_contextual("contract")
            || self.at_contextual("script")
            || self.at_contextual("utxo")
            || self.at_contextual("token")
            || self.at_contextual("test")
    }

    pub(crate) fn sync_to_top_level(&mut self) {
        self.recovering = true;
        let mut brace_depth = 0usize;
        while !self.at_eof() {
            if brace_depth == 0 && self.is_top_level_start() {
                break;
            }
            match self.peek() {
                TokenKind::LBrace => {
                    brace_depth += 1;
                    self.bump();
                }
                TokenKind::RBrace => {
                    brace_depth = brace_depth.saturating_sub(1);
                    self.bump();
                }
                _ => {
                    self.bump();
                }
            }
        }
        self.recovering = false;
    }

    pub(crate) fn sync_to_stmt_end(&mut self) {
        self.recovering = true;
        let mut brace_depth = 0usize;
        let mut paren_depth = 0usize;
        while !self.at_eof() {
            if brace_depth == 0 && paren_depth == 0 {
                match self.peek() {
                    TokenKind::Semi => {
                        self.bump();
                        break;
                    }
                    TokenKind::RBrace => break,
                    TokenKind::KwLet
                    | TokenKind::KwWhile
                    | TokenKind::KwReturn
                    | TokenKind::KwResume
                    | TokenKind::KwTry => break,
                    _ => {}
                }
            }
            match self.peek() {
                TokenKind::LBrace => brace_depth += 1,
                TokenKind::RBrace => brace_depth = brace_depth.saturating_sub(1),
                TokenKind::LParen => paren_depth += 1,
                TokenKind::RParen => paren_depth = paren_depth.saturating_sub(1),
                _ => {}
            }
            self.bump();
        }
        self.recovering = false;
    }

    pub(crate) fn sync_to_delim_or_comma(&mut self, close: TokenKind) {
        self.recovering = true;
        let mut depth = 0usize;
        while !self.at_eof() {
            if depth == 0 && (self.at(TokenKind::Comma) || self.at(close)) {
                break;
            }
            match self.peek() {
                TokenKind::LParen | TokenKind::LBrace => depth += 1,
                TokenKind::RParen | TokenKind::RBrace => {
                    if depth == 0 {
                        break;
                    }
                    depth -= 1;
                }
                _ => {}
            }
            self.bump();
        }
        self.recovering = false;
    }

    pub(crate) fn sync_to_rbrace(&mut self) {
        self.recovering = true;
        let mut depth = 0usize;
        while !self.at_eof() {
            if depth == 0 && self.at(TokenKind::RBrace) {
                break;
            }
            match self.peek() {
                TokenKind::LBrace => depth += 1,
                TokenKind::RBrace => depth = depth.saturating_sub(1),
                _ => {}
            }
            self.bump();
        }
        self.recovering = false;
    }
}

#[cfg(test)]
pub(crate) mod test_helpers {
    use starstream_types::{
        ModuleId, Spanned,
        ast::{Definition, Expr, Pattern, Statement, TypeAnnotation},
    };

    use super::{ParseError, Parser, lexer};

    fn make_parser(source: &str) -> Parser<'_> {
        let lexed = lexer::lex(source, ModuleId::ENTRY);
        Parser::new(source, ModuleId::ENTRY, lexed.tokens, lexed.errors)
    }

    pub(crate) fn parse_expr_str(source: &str) -> Result<Spanned<Expr>, Vec<ParseError>> {
        let mut p = make_parser(source);
        let expr = p.parse_expr();
        if !p.at_eof() {
            p.error_unexpected("the end of the expression");
        }
        if p.errors.is_empty() {
            Ok(expr.expect("expression with no errors"))
        } else {
            Err(p.errors)
        }
    }

    pub(crate) fn parse_stmt_str(source: &str) -> Result<Statement, Vec<ParseError>> {
        let mut p = make_parser(source);
        let stmt = p.parse_statement();
        if !p.at_eof() {
            p.error_unexpected("the end of the statement");
        }
        if p.errors.is_empty() {
            Ok(stmt.expect("statement with no errors"))
        } else {
            Err(p.errors)
        }
    }

    pub(crate) fn parse_def_str(source: &str) -> Result<Definition, Vec<ParseError>> {
        let mut p = make_parser(source);
        let def = p.parse_definition();
        if !p.at_eof() {
            p.error_unexpected("the end of the definition");
        }
        if p.errors.is_empty() {
            Ok(def.expect("definition with no errors").node)
        } else {
            Err(p.errors)
        }
    }

    pub(crate) fn parse_type_str(source: &str) -> Result<TypeAnnotation, Vec<ParseError>> {
        let mut p = make_parser(source);
        let ty = p.parse_type_annotation();
        if !p.at_eof() {
            p.error_unexpected("the end of the type annotation");
        }
        if p.errors.is_empty() {
            Ok(ty.expect("type with no errors"))
        } else {
            Err(p.errors)
        }
    }

    pub(crate) fn parse_pattern_str(source: &str) -> Result<Pattern, Vec<ParseError>> {
        let mut p = make_parser(source);
        let pat = p.parse_pattern();
        if !p.at_eof() {
            p.error_unexpected("the end of the pattern");
        }
        if p.errors.is_empty() {
            Ok(pat.expect("pattern with no errors"))
        } else {
            Err(p.errors)
        }
    }
}
