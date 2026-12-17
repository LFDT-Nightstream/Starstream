use starstream_types::ast::{IntegerLiteral, Literal, Pattern, StructPatternField};

use super::{
    Parser,
    error::{ParseContext, ParseError},
    token::TokenKind,
};

impl Parser<'_> {
    pub(crate) fn parse_pattern(&mut self) -> Option<Pattern> {
        self.with_context(ParseContext::Pattern, |p| match p.peek() {
            TokenKind::Underscore => {
                let tok = p.bump();
                Some(Pattern::Wildcard { span: tok.span })
            }

            TokenKind::Int(radix) => {
                let tok = p.bump();
                let raw = p.text_of(tok.span);
                let digits = raw.strip_prefix(radix.prefix()).unwrap_or(raw);
                Some(Pattern::Literal {
                    value: Literal::Integer(IntegerLiteral::new(digits, radix)),
                    span: tok.span,
                })
            }

            TokenKind::KwTrue => {
                let tok = p.bump();
                Some(Pattern::Literal {
                    value: Literal::Boolean(true),
                    span: tok.span,
                })
            }

            TokenKind::KwFalse => {
                let tok = p.bump();
                Some(Pattern::Literal {
                    value: Literal::Boolean(false),
                    span: tok.span,
                })
            }

            TokenKind::Minus => {
                let minus = p.bump();
                let end = if matches!(p.peek(), TokenKind::Int(_)) {
                    p.bump().span
                } else {
                    minus.span
                };
                p.error(ParseError::negative_pattern_literal(minus.span.union(end)));
                None
            }

            TokenKind::LParen => p.parse_paren_pattern(),

            TokenKind::Ident => p.parse_named_pattern(),

            _ => {
                p.error_unexpected(
                    "a pattern (such as a variable name, `_`, literal, or constructor)",
                );
                None
            }
        })
    }

    fn parse_paren_pattern(&mut self) -> Option<Pattern> {
        let open = self.bump(); // '('

        // B8 #2: `( )` and `(/* c */)` parse cleanly as the unit literal pattern.
        if let Some(close) = self.eat(TokenKind::RParen) {
            return Some(Pattern::Literal {
                value: Literal::Unit,
                span: open.span.union(close.span),
            });
        }

        let first = self.parse_pattern()?;

        if self.eat(TokenKind::Comma).is_none() {
            let close = self.expect_closing(open.span, "`(`", TokenKind::RParen);
            let span = close.map_or_else(|| self.span_from(open.span), |c| open.span.union(c.span));
            self.error(
                ParseError::new("Parenthesized single patterns are not supported", span)
                    .with_label("expected `,` followed by another pattern")
                    .with_help(
                        "Tuple patterns need at least two elements, like `(a, b)`. For a single pattern, remove the parentheses.",
                    ),
            );
            return Some(first);
        }

        if let Some(close) = self.eat(TokenKind::RParen) {
            let span = open.span.union(close.span);
            self.error(ParseError::single_element_tuple(span, "pattern"));
            return Some(first);
        }

        let mut fields = vec![first];
        while !self.at(TokenKind::RParen) && !self.at_eof() {
            if let Some(pat) = self.parse_pattern() {
                fields.push(pat);
            } else {
                self.sync_to_delim_or_comma(TokenKind::RParen);
            }
            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }

        let close = self.expect_closing(open.span, "tuple pattern `(`", TokenKind::RParen);
        let span = close.map_or_else(|| self.span_from(open.span), |c| open.span.union(c.span));
        Some(Pattern::AnonTuple { fields, span })
    }

    fn parse_named_pattern(&mut self) -> Option<Pattern> {
        let name = self.parse_scoped_name()?;

        if let Some(open) = self.eat(TokenKind::LBrace) {
            let mut fields = Vec::new();
            while !self.at(TokenKind::RBrace) && !self.at_eof() {
                if let Some(field_name) = self.expect_ident() {
                    let pattern = if self.eat(TokenKind::Colon).is_some() {
                        match self.parse_pattern() {
                            Some(pat) => pat,
                            None => {
                                self.sync_to_delim_or_comma(TokenKind::RBrace);
                                Pattern::Name(vec![field_name.clone()])
                            }
                        }
                    } else {
                        Pattern::Name(vec![field_name.clone()])
                    };
                    fields.push(StructPatternField {
                        name: field_name,
                        pattern: Box::new(pattern),
                    });
                } else {
                    self.sync_to_delim_or_comma(TokenKind::RBrace);
                }

                if self.eat(TokenKind::Comma).is_none() {
                    break;
                }
            }
            self.expect_closing(open.span, "struct pattern `{`", TokenKind::RBrace);
            Some(Pattern::Struct { name, fields })
        } else if let Some(open) = self.eat(TokenKind::LParen) {
            let mut fields = Vec::new();
            while !self.at(TokenKind::RParen) && !self.at_eof() {
                if let Some(pat) = self.parse_pattern() {
                    fields.push(pat);
                } else {
                    self.sync_to_delim_or_comma(TokenKind::RParen);
                }
                if self.eat(TokenKind::Comma).is_none() {
                    break;
                }
            }
            self.expect_closing(open.span, "tuple variant pattern `(`", TokenKind::RParen);
            Some(Pattern::Tuple { name, fields })
        } else {
            Some(Pattern::Name(name))
        }
    }
}
