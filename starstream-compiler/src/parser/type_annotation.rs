use starstream_types::{
    Span,
    ast::{Identifier, TypeAnnotation},
};

use super::{
    Parser,
    error::{ParseContext, ParseError},
    token::TokenKind,
};

impl Parser<'_> {
    pub(crate) fn parse_type_annotation(&mut self) -> Option<TypeAnnotation> {
        self.with_context(ParseContext::TypeAnnotation, |p| {
            if p.at(TokenKind::LParen) {
                p.parse_paren_type()
            } else {
                p.parse_named_type()
            }
        })
    }

    fn parse_paren_type(&mut self) -> Option<TypeAnnotation> {
        let open = self.bump(); // '('

        // Unit type `()` (with any whitespace/comments between `(` and `)`).
        if let Some(close) = self.eat(TokenKind::RParen) {
            let span = open.span.union(close.span);
            return Some(TypeAnnotation::Named {
                name: vec![Identifier::new("()", span)],
                generics: Vec::new(),
            });
        }

        let first = self.parse_type_annotation()?;

        // Must have a comma for an anonymous tuple type `(A, B)`.
        if self.eat(TokenKind::Comma).is_none() {
            let close = self.expect_closing(open.span, "`(`", TokenKind::RParen);
            let span = close.map_or_else(|| self.span_from(open.span), |c| open.span.union(c.span));
            self.error(
                ParseError::new(
                    "Parenthesized single types are not valid tuple types",
                    span,
                )
                .with_label("expected `,` followed by another type")
                .with_help(
                    "Tuple types need at least two elements, like `(i64, bool)`. For a single type, remove the parentheses.",
                ),
            );
            return Some(first);
        }

        // Trailing comma immediately after first element: `(A,)` is invalid.
        if let Some(close) = self.eat(TokenKind::RParen) {
            let span = open.span.union(close.span);
            self.error(ParseError::single_element_tuple(span, "type"));
            return Some(first);
        }

        let mut items = vec![first];
        while !self.at(TokenKind::RParen) && !self.at_eof() {
            if let Some(item) = self.parse_type_annotation() {
                items.push(item);
            } else {
                self.sync_to_delim_or_comma(TokenKind::RParen);
            }
            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }

        let close = self.expect_closing(open.span, "tuple type `(`", TokenKind::RParen);
        let span = close.map_or_else(|| self.span_from(open.span), |c| open.span.union(c.span));
        Some(TypeAnnotation::Tuple { items, span })
    }

    fn parse_named_type(&mut self) -> Option<TypeAnnotation> {
        let name = self.parse_scoped_name()?;
        let mut generics = Vec::new();

        if let Some(open) = self.eat(TokenKind::Lt) {
            if let Some(close_span) = self.eat_closing_gt() {
                let span = Span::from_offsets(self.module, open.span.start, close_span.end);
                self.error(ParseError::empty_generic_args(span));
            } else {
                while !self.at(TokenKind::Gt) && !self.at(TokenKind::Shr) && !self.at_eof() {
                    if let Some(arg) = self.parse_type_annotation() {
                        generics.push(arg);
                    } else {
                        self.sync_to_delim_or_comma(TokenKind::Gt);
                        if self.at(TokenKind::Gt) || self.at(TokenKind::Shr) {
                            break;
                        }
                    }
                    if self.eat(TokenKind::Comma).is_none() {
                        break;
                    }
                }
                if self.eat_closing_gt().is_none() {
                    let found = self.found_desc();
                    let span = self.peek_span();
                    self.error(ParseError::unclosed_delimiter(
                        open.span,
                        "generic argument list `<`",
                        "`>`",
                        &found,
                        span,
                        self.current_context(),
                    ));
                }
            }
        }

        Some(TypeAnnotation::Named { name, generics })
    }
}
