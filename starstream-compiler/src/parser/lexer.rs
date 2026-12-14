use starstream_types::{Comment, ModuleId, Span, ast::IntegerRadix};

use super::{
    error::ParseError,
    token::{Token, TokenKind},
};

/// Result of lexing a Starstream source file.
pub struct LexOutput {
    pub shebang: Option<Comment>,
    pub tokens: Vec<Token>,
    pub comments: Vec<Comment>,
    pub errors: Vec<ParseError>,
}

/// Tokenize a Starstream source string in a single pass.
///
/// - Shebangs (`#!...`) are only recognized at byte offset 0 (D3).
/// - Line comments (`//`, `///`) end at LF (`\n`) or EOF only (D1).
/// - All comments are collected in source order into `LexOutput::comments`.
/// - Standalone `_` lexes as `TokenKind::Underscore`; `_0` / `_foo` lex as `TokenKind::Ident`.
pub fn lex(source: &str, module: ModuleId) -> LexOutput {
    let mut lexer = Lexer {
        source,
        bytes: source.as_bytes(),
        module,
        pos: 0,
        shebang: None,
        tokens: Vec::new(),
        comments: Vec::new(),
        errors: Vec::new(),
    };
    lexer.run();
    LexOutput {
        shebang: lexer.shebang,
        tokens: lexer.tokens,
        comments: lexer.comments,
        errors: lexer.errors,
    }
}

struct Lexer<'a> {
    source: &'a str,
    bytes: &'a [u8],
    module: ModuleId,
    pos: usize,
    shebang: Option<Comment>,
    tokens: Vec<Token>,
    comments: Vec<Comment>,
    errors: Vec<ParseError>,
}

impl<'a> Lexer<'a> {
    fn span(&self, start: usize, end: usize) -> Span {
        Span::from_offsets(self.module, start, end)
    }

    fn peek_byte(&self) -> Option<u8> {
        self.bytes.get(self.pos).copied()
    }

    fn peek_byte_at(&self, offset: usize) -> Option<u8> {
        self.bytes.get(self.pos + offset).copied()
    }

    fn run(&mut self) {
        // D3: Shebang is recognized ONLY at byte offset 0 before any trivia,
        // and must terminate with a newline (`\n`).
        if self.bytes.starts_with(b"#!") {
            let start = 0;
            self.pos = 2;
            while let Some(b) = self.peek_byte() {
                if b == b'\n' {
                    break;
                }
                self.pos += 1;
            }
            if self.peek_byte() == Some(b'\n') {
                self.shebang = Some(Comment(self.span(start, self.pos)));
                self.pos += 1;
            } else {
                self.errors
                    .push(ParseError::unterminated_shebang(self.span(start, self.pos)));
            }
        }

        loop {
            self.skip_trivia();
            let start = self.pos;
            let Some(b) = self.peek_byte() else {
                break;
            };

            match b {
                // D3: `#!` after leading whitespace/comments is a dedicated error.
                b'#' if self.peek_byte_at(1) == Some(b'!') => {
                    self.pos += 2;
                    while let Some(c) = self.peek_byte() {
                        if c == b'\n' {
                            break;
                        }
                        self.pos += 1;
                    }
                    self.errors
                        .push(ParseError::shebang_not_at_start(self.span(start, self.pos)));
                }

                // String literal
                b'"' => self.lex_string(),

                // Integer literal
                b'0'..=b'9' => self.lex_number(),

                // Identifier, keyword, or standalone `_`
                b'a'..=b'z' | b'A'..=b'Z' | b'_' => self.lex_ident_or_keyword(),

                // Delimiters
                b'(' => self.emit_single(TokenKind::LParen),
                b')' => self.emit_single(TokenKind::RParen),
                b'{' => self.emit_single(TokenKind::LBrace),
                b'}' => self.emit_single(TokenKind::RBrace),

                // Single-char punctuation
                b',' => self.emit_single(TokenKind::Comma),
                b';' => self.emit_single(TokenKind::Semi),
                b'.' => self.emit_single(TokenKind::Dot),
                b'+' => self.emit_single(TokenKind::Plus),
                b'*' => self.emit_single(TokenKind::Star),
                b'/' => self.emit_single(TokenKind::Slash),
                b'%' => self.emit_single(TokenKind::Percent),
                b'^' => self.emit_single(TokenKind::Caret),

                // 1- or 2-char operators
                b':' => {
                    if self.peek_byte_at(1) == Some(b':') {
                        self.emit_double(TokenKind::ColonColon);
                    } else {
                        self.emit_single(TokenKind::Colon);
                    }
                }
                b'-' => {
                    if self.peek_byte_at(1) == Some(b'>') {
                        self.emit_double(TokenKind::Arrow);
                    } else {
                        self.emit_single(TokenKind::Minus);
                    }
                }
                b'=' => match self.peek_byte_at(1) {
                    Some(b'=') => self.emit_double(TokenKind::EqEq),
                    Some(b'>') => self.emit_double(TokenKind::FatArrow),
                    _ => self.emit_single(TokenKind::Eq),
                },
                b'!' => {
                    if self.peek_byte_at(1) == Some(b'=') {
                        self.emit_double(TokenKind::BangEq);
                    } else {
                        self.emit_single(TokenKind::Bang);
                    }
                }
                b'<' => match self.peek_byte_at(1) {
                    Some(b'<') => self.emit_double(TokenKind::Shl),
                    Some(b'=') => self.emit_double(TokenKind::LtEq),
                    _ => self.emit_single(TokenKind::Lt),
                },
                b'>' => match self.peek_byte_at(1) {
                    Some(b'>') => self.emit_double(TokenKind::Shr),
                    Some(b'=') => self.emit_double(TokenKind::GtEq),
                    _ => self.emit_single(TokenKind::Gt),
                },
                b'&' => {
                    if self.peek_byte_at(1) == Some(b'&') {
                        self.emit_double(TokenKind::AndAnd);
                    } else {
                        self.emit_single(TokenKind::Amp);
                    }
                }
                b'|' => {
                    if self.peek_byte_at(1) == Some(b'|') {
                        self.emit_double(TokenKind::OrOr);
                    } else {
                        self.emit_single(TokenKind::Pipe);
                    }
                }

                // Anything else (ASCII or UTF-8)
                _ => {
                    let ch = self.source[self.pos..].chars().next().unwrap();
                    self.pos += ch.len_utf8();
                    self.errors
                        .push(ParseError::unexpected_char(self.span(start, self.pos), ch));
                }
            }
        }

        let eof = self.source.len();
        self.tokens.push(Token {
            kind: TokenKind::Eof,
            span: self.span(eof, eof),
        });
    }

    fn emit_single(&mut self, kind: TokenKind) {
        let start = self.pos;
        self.pos += 1;
        self.tokens.push(Token {
            kind,
            span: self.span(start, self.pos),
        });
    }

    fn emit_double(&mut self, kind: TokenKind) {
        let start = self.pos;
        self.pos += 2;
        self.tokens.push(Token {
            kind,
            span: self.span(start, self.pos),
        });
    }

    /// Skip whitespace and collect line/block comments into `self.comments`.
    fn skip_trivia(&mut self) {
        loop {
            // Fast-path ASCII whitespace, fallback to Unicode whitespace.
            while let Some(b) = self.peek_byte() {
                if b.is_ascii_whitespace() {
                    self.pos += 1;
                } else if b >= 0x80 {
                    let ch = self.source[self.pos..].chars().next().unwrap();
                    if ch.is_whitespace() {
                        self.pos += ch.len_utf8();
                    } else {
                        break;
                    }
                } else {
                    break;
                }
            }

            // Line comment `//` (including doc comments `///`).
            // D1: Terminates ONLY at LF (`\n`) or EOF — never on bare `\r` or U+2028/U+2029.
            if self.peek_byte() == Some(b'/') && self.peek_byte_at(1) == Some(b'/') {
                let start = self.pos;
                self.pos += 2;
                while let Some(b) = self.peek_byte() {
                    if b == b'\n' {
                        break;
                    }
                    self.pos += 1;
                }
                self.comments.push(Comment(self.span(start, self.pos)));
                if self.peek_byte() == Some(b'\n') {
                    self.pos += 1;
                }
                continue;
            }

            // Block comment `/* ... */` (non-nested).
            if self.peek_byte() == Some(b'/') && self.peek_byte_at(1) == Some(b'*') {
                let start = self.pos;
                self.pos += 2;
                let mut closed = false;
                while self.pos < self.bytes.len() {
                    if self.bytes[self.pos] == b'*' && self.peek_byte_at(1) == Some(b'/') {
                        self.pos += 2;
                        closed = true;
                        break;
                    }
                    self.pos += 1;
                }
                if closed {
                    self.comments.push(Comment(self.span(start, self.pos)));
                } else {
                    self.errors.push(ParseError::unterminated_block_comment(
                        self.span(start, start + 2),
                    ));
                }
                continue;
            }

            break;
        }
    }

    fn lex_ident_or_keyword(&mut self) {
        let start = self.pos;
        self.pos += 1;
        while let Some(b) = self.peek_byte() {
            if b.is_ascii_alphanumeric() || b == b'_' {
                self.pos += 1;
            } else {
                break;
            }
        }
        let text = &self.source[start..self.pos];
        let kind = if text == "_" {
            TokenKind::Underscore
        } else {
            TokenKind::keyword_from_str(text).unwrap_or(TokenKind::Ident)
        };
        self.tokens.push(Token {
            kind,
            span: self.span(start, self.pos),
        });
    }

    fn lex_number(&mut self) {
        let start = self.pos;
        let radix = if self.peek_byte() == Some(b'0') {
            match self.peek_byte_at(1) {
                Some(b'x') => {
                    self.pos += 2;
                    IntegerRadix::Hexadecimal
                }
                Some(b'o') => {
                    self.pos += 2;
                    IntegerRadix::Octal
                }
                Some(b'b') => {
                    self.pos += 2;
                    IntegerRadix::Binary
                }
                _ => IntegerRadix::Decimal,
            }
        } else {
            IntegerRadix::Decimal
        };

        let digits_start = self.pos;
        while let Some(b) = self.peek_byte() {
            if b.is_ascii_alphanumeric() || b == b'_' {
                self.pos += 1;
            } else {
                break;
            }
        }

        let digits = &self.source[digits_start..self.pos];
        let full = &self.source[start..self.pos];
        let span = self.span(start, self.pos);

        if digits.is_empty() {
            let (name, example) = match radix {
                IntegerRadix::Hexadecimal => ("hexadecimal", "0xff"),
                IntegerRadix::Octal => ("octal", "0o755"),
                IntegerRadix::Binary => ("binary", "0b1010"),
                IntegerRadix::Decimal => ("decimal", "42"),
            };
            self.errors.push(ParseError::invalid_number(
                span,
                format!(
                    "Incomplete {name} literal `{full}`: expected digits after `{}`",
                    radix.prefix()
                ),
                format!(
                    "Add at least one digit after `{}`, like `{example}`.",
                    radix.prefix()
                ),
            ));
        } else if digits.contains('_') {
            let cleaned: String = full.chars().filter(|&c| c != '_').collect();
            self.errors.push(ParseError::invalid_number(
                span,
                format!("Underscores are not supported in integer literal `{full}`"),
                format!("Write `{cleaned}` without underscores."),
            ));
        } else if let Some(bad) = digits.chars().find(|c| !c.is_digit(radix.base())) {
            let (name, allowed) = match radix {
                IntegerRadix::Hexadecimal => ("hexadecimal", "0-9 and a-f / A-F"),
                IntegerRadix::Octal => ("octal", "0-7"),
                IntegerRadix::Binary => ("binary", "0 and 1"),
                IntegerRadix::Decimal => ("decimal", "0-9"),
            };
            self.errors.push(ParseError::invalid_number(
                span,
                format!("Invalid character `{bad}` in {name} literal `{full}`"),
                format!(
                    "{} literals can only contain digits {allowed}.",
                    capitalize(name)
                ),
            ));
        }

        // Always emit the token so the parser can continue without a bogus
        // follow-on "expected expression" diagnostic.
        self.tokens.push(Token {
            kind: TokenKind::Int(radix),
            span,
        });
    }

    fn lex_string(&mut self) {
        let start = self.pos;
        self.pos += 1; // opening '"'

        let mut closed = false;
        while self.pos < self.bytes.len() {
            match self.bytes[self.pos] {
                b'"' => {
                    self.pos += 1;
                    closed = true;
                    break;
                }
                b'\\' => {
                    let esc_start = self.pos;
                    self.pos += 1;
                    if let Some(ch) = self.source[self.pos..].chars().next() {
                        self.pos += ch.len_utf8();
                        if !matches!(ch, '\\' | '"' | 'n' | 'r' | 't') {
                            self.errors.push(ParseError::invalid_escape(
                                self.span(esc_start, self.pos),
                                ch,
                            ));
                        }
                    } else {
                        break;
                    }
                }
                b if b < 0x80 => {
                    self.pos += 1;
                }
                _ => {
                    let ch = self.source[self.pos..].chars().next().unwrap();
                    self.pos += ch.len_utf8();
                }
            }
        }

        if !closed {
            self.errors
                .push(ParseError::unterminated_string(self.span(start, start + 1)));
        }

        self.tokens.push(Token {
            kind: TokenKind::String,
            span: self.span(start, self.pos),
        });
    }
}

/// Decode the contents of a lexed `TokenKind::String` slice (including surrounding quotes).
#[must_use]
pub fn unescape_string(raw: &str) -> String {
    let inner = raw
        .strip_prefix('"')
        .unwrap_or(raw)
        .strip_suffix('"')
        .unwrap_or(raw);
    let mut out = String::with_capacity(inner.len());
    let mut chars = inner.chars();
    while let Some(ch) = chars.next() {
        if ch == '\\' {
            if let Some(esc) = chars.next() {
                match esc {
                    '\\' => out.push('\\'),
                    '"' => out.push('"'),
                    'n' => out.push('\n'),
                    'r' => out.push('\r'),
                    't' => out.push('\t'),
                    other => out.push(other),
                }
            }
        } else {
            out.push(ch);
        }
    }
    out
}

fn capitalize(s: &str) -> String {
    let mut chars = s.chars();
    match chars.next() {
        None => String::new(),
        Some(first) => first.to_uppercase().collect::<String>() + chars.as_str(),
    }
}
