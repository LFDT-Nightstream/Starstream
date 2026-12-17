use starstream_types::{
    Arguments, Span,
    ast::{
        BinaryOp, Expr, IfCondition, IntegerLiteral, Literal, MatchArm, Spanned,
        StructFieldInitializer, UnaryOp,
    },
};

use super::{
    Parser,
    error::{ParseContext, ParseError},
    token::TokenKind,
};

const PREFIX_BP: u8 = 21;
const POSTFIX_BP: u8 = 23;

fn infix_binding_power(kind: TokenKind) -> Option<(u8, u8, BinaryOp)> {
    Some(match kind {
        TokenKind::OrOr => (1, 2, BinaryOp::Or),
        TokenKind::AndAnd => (3, 4, BinaryOp::And),
        TokenKind::EqEq => (5, 6, BinaryOp::Equal),
        TokenKind::BangEq => (5, 6, BinaryOp::NotEqual),
        TokenKind::Lt => (7, 8, BinaryOp::Less),
        TokenKind::LtEq => (7, 8, BinaryOp::LessEqual),
        TokenKind::Gt => (7, 8, BinaryOp::Greater),
        TokenKind::GtEq => (7, 8, BinaryOp::GreaterEqual),
        TokenKind::Pipe => (9, 10, BinaryOp::BitOr),
        TokenKind::Caret => (11, 12, BinaryOp::BitXor),
        TokenKind::Amp => (13, 14, BinaryOp::BitAnd),
        TokenKind::Shl => (15, 16, BinaryOp::ShiftLeft),
        TokenKind::Shr => (15, 16, BinaryOp::ShiftRight),
        TokenKind::Plus => (17, 18, BinaryOp::Add),
        TokenKind::Minus => (17, 18, BinaryOp::Subtract),
        TokenKind::Star => (19, 20, BinaryOp::Multiply),
        TokenKind::Slash => (19, 20, BinaryOp::Divide),
        TokenKind::Percent => (19, 20, BinaryOp::Remainder),
        _ => return None,
    })
}

/// D8: Call targets must be an identifier / scoped name or a field access
/// (after peeling any surrounding grouping parentheses).
fn is_valid_callee(expr: &Expr) -> bool {
    match expr {
        Expr::Grouping(inner) => is_valid_callee(&inner.node),
        Expr::ScopedName(_) | Expr::FieldAccess { .. } => true,
        _ => false,
    }
}

impl Parser<'_> {
    pub(crate) fn parse_expr(&mut self) -> Option<Spanned<Expr>> {
        self.parse_expr_bp(0, true)
    }

    pub(crate) fn parse_expr_no_struct(&mut self) -> Option<Spanned<Expr>> {
        self.parse_expr_bp(0, false)
    }

    /// Pratt expression parser with `allow_struct_literal` restriction (D2).
    fn parse_expr_bp(&mut self, min_bp: u8, allow_struct_literal: bool) -> Option<Spanned<Expr>> {
        let mut lhs = self.parse_prefix_or_primary(allow_struct_literal)?;

        loop {
            // Postfix operators: `.field` and `(args)`
            if POSTFIX_BP >= min_bp {
                if self.eat(TokenKind::Dot).is_some() {
                    if let Some(field) = self.expect_ident() {
                        let span = lhs.span.union(field.span);
                        lhs = Spanned::new(
                            Expr::FieldAccess {
                                target: Box::new(lhs),
                                field,
                            },
                            span,
                        );
                    }
                    continue;
                }

                if self.at(TokenKind::LParen) {
                    let callee_span = lhs.span;
                    let callee_name = lhs.node.name().map(str::to_string);
                    let valid_callee = is_valid_callee(&lhs.node);
                    let (args, close_span) = self.parse_call_arguments(callee_name);
                    if !valid_callee {
                        self.error(ParseError::invalid_call_target(callee_span));
                    }
                    let span = callee_span.union(close_span);
                    lhs = Spanned::new(
                        Expr::Call {
                            callee: Box::new(lhs),
                            args,
                        },
                        span,
                    );
                    continue;
                }
            }

            // Infix binary operators
            let Some((l_bp, r_bp, op)) = infix_binding_power(self.peek()) else {
                break;
            };
            if l_bp < min_bp {
                break;
            }
            self.bump(); // operator

            let rhs = match self.parse_expr_bp(r_bp, allow_struct_literal) {
                Some(rhs) => rhs,
                None => return Some(lhs),
            };
            let span = lhs.span.union(rhs.span);
            lhs = Spanned::new(
                Expr::Binary {
                    op,
                    left: Box::new(lhs),
                    right: Box::new(rhs),
                },
                span,
            );
        }

        Some(lhs)
    }

    fn parse_prefix_or_primary(&mut self, allow_struct_literal: bool) -> Option<Spanned<Expr>> {
        match self.peek() {
            TokenKind::Minus => {
                let op_tok = self.bump();
                let operand = self.parse_expr_bp(PREFIX_BP, allow_struct_literal)?;
                let span = op_tok.span.union(operand.span);
                Some(Spanned::new(
                    Expr::Unary {
                        op: UnaryOp::Negate,
                        expr: Box::new(operand),
                    },
                    span,
                ))
            }
            TokenKind::Bang => {
                let op_tok = self.bump();
                let operand = self.parse_expr_bp(PREFIX_BP, allow_struct_literal)?;
                let span = op_tok.span.union(operand.span);
                Some(Spanned::new(
                    Expr::Unary {
                        op: UnaryOp::Not,
                        expr: Box::new(operand),
                    },
                    span,
                ))
            }
            TokenKind::Plus => {
                let op_tok = self.bump();
                self.error(ParseError::unary_plus_not_supported(op_tok.span));
                self.parse_expr_bp(PREFIX_BP, allow_struct_literal)
            }
            _ => self.parse_primary(allow_struct_literal),
        }
    }

    fn parse_primary(&mut self, allow_struct_literal: bool) -> Option<Spanned<Expr>> {
        match self.peek() {
            TokenKind::LParen => self.parse_paren_expr(),

            TokenKind::Int(radix) => {
                let tok = self.bump();
                let raw = self.text_of(tok.span);
                let digits = raw.strip_prefix(radix.prefix()).unwrap_or(raw);
                Some(Spanned::new(
                    Expr::Literal(Literal::Integer(IntegerLiteral::new(digits, radix))),
                    tok.span,
                ))
            }

            TokenKind::KwTrue => {
                let tok = self.bump();
                Some(Spanned::new(
                    Expr::Literal(Literal::Boolean(true)),
                    tok.span,
                ))
            }

            TokenKind::KwFalse => {
                let tok = self.bump();
                Some(Spanned::new(
                    Expr::Literal(Literal::Boolean(false)),
                    tok.span,
                ))
            }

            TokenKind::KwError => {
                let tok = self.bump();
                Some(Spanned::new(Expr::Error, tok.span))
            }

            TokenKind::KwDisclose => self.parse_disclose_expr(),
            TokenKind::KwEmit => self.parse_effectful_call_expr(EffectfulCallKind::Emit),
            TokenKind::KwRaise => self.parse_effectful_call_expr(EffectfulCallKind::Raise),
            TokenKind::KwRuntime => self.parse_effectful_call_expr(EffectfulCallKind::Runtime),
            TokenKind::KwYield => self.parse_yield_expr(),
            TokenKind::KwIf => self.parse_if_expr(),
            TokenKind::KwMatch => self.parse_match_expr(),

            TokenKind::LBrace => {
                let block = self.parse_block()?;
                let span = block.span;
                Some(Spanned::new(Expr::Block(Box::new(block)), span))
            }

            TokenKind::Ident => self.parse_scoped_name_or_struct_literal(allow_struct_literal),

            TokenKind::Underscore => {
                let tok = self.bump();
                self.error(ParseError::underscore_as_identifier(
                    tok.span,
                    self.current_context(),
                ));
                None
            }

            _ => {
                self.error_unexpected("an expression");
                None
            }
        }
    }

    fn parse_paren_expr(&mut self) -> Option<Spanned<Expr>> {
        let open = self.bump(); // '('

        self.with_context(
            ParseContext::TupleOrGroup {
                open_paren: open.span,
            },
            |p| {
                // Unit literal `()` (including `( )` and `(/* c */)`).
                if let Some(close) = p.eat(TokenKind::RParen) {
                    return Some(Spanned::new(
                        Expr::Literal(Literal::Unit),
                        open.span.union(close.span),
                    ));
                }

                let first = p.parse_expr()?;

                if p.eat(TokenKind::Comma).is_some() {
                    // Single element with trailing comma: `(a,)` is invalid.
                    if let Some(close) = p.eat(TokenKind::RParen) {
                        let span = open.span.union(close.span);
                        p.error(ParseError::single_element_tuple(span, "expression"));
                        return Some(Spanned::new(Expr::Grouping(Box::new(first)), span));
                    }

                    let mut items = vec![first];
                    while !p.at(TokenKind::RParen) && !p.at_eof() {
                        if let Some(item) = p.parse_expr() {
                            items.push(item);
                        } else {
                            p.sync_to_delim_or_comma(TokenKind::RParen);
                        }
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                    }
                    let close = p.expect_closing(open.span, "tuple `(`", TokenKind::RParen);
                    let span =
                        close.map_or_else(|| p.span_from(open.span), |c| open.span.union(c.span));
                    Some(Spanned::new(Expr::Tuple(items), span))
                } else {
                    let close = p.expect_closing(open.span, "`(`", TokenKind::RParen);
                    let span =
                        close.map_or_else(|| p.span_from(open.span), |c| open.span.union(c.span));
                    Some(Spanned::new(Expr::Grouping(Box::new(first)), span))
                }
            },
        )
    }

    fn parse_scoped_name_or_struct_literal(
        &mut self,
        allow_struct_literal: bool,
    ) -> Option<Spanned<Expr>> {
        let start = self.peek_span();
        let name = self.parse_scoped_name()?;
        let name_span = self.span_from(start);

        if allow_struct_literal && self.at(TokenKind::LBrace) {
            let open = self.bump();
            let display_name = name
                .iter()
                .map(|i| i.as_str())
                .collect::<Vec<_>>()
                .join("::");
            self.with_context(
                ParseContext::StructLiteral {
                    name: display_name,
                    open_brace: open.span,
                },
                |p| {
                    let mut fields = Vec::new();
                    while !p.at(TokenKind::RBrace) && !p.at_eof() {
                        let Some(field_name) = p.expect_ident() else {
                            p.sync_to_delim_or_comma(TokenKind::RBrace);
                            if p.eat(TokenKind::Comma).is_none() {
                                break;
                            }
                            continue;
                        };
                        if p.expect(TokenKind::Colon).is_none() {
                            p.sync_to_delim_or_comma(TokenKind::RBrace);
                            if p.eat(TokenKind::Comma).is_none() {
                                break;
                            }
                            continue;
                        }
                        if let Some(value) = p.parse_expr() {
                            fields.push(StructFieldInitializer {
                                name: field_name,
                                value,
                            });
                        } else {
                            p.sync_to_delim_or_comma(TokenKind::RBrace);
                        }
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                    }
                    let close =
                        p.expect_closing(open.span, "struct literal `{`", TokenKind::RBrace);
                    let span = close.map_or_else(|| p.span_from(start), |c| start.union(c.span));
                    Some(Spanned::new(Expr::StructConstructor { name, fields }, span))
                },
            )
        } else {
            Some(Spanned::new(Expr::ScopedName(name), name_span))
        }
    }

    pub(crate) fn parse_call_arguments(
        &mut self,
        callee_name: Option<String>,
    ) -> (Arguments, Span) {
        let Some(open) = self.expect(TokenKind::LParen) else {
            return (Vec::new(), self.prev_span());
        };

        self.with_context(
            ParseContext::CallArgs {
                callee_name,
                open_paren: open.span,
            },
            |p| {
                let mut args = Vec::new();
                while !p.at(TokenKind::RParen) && !p.at_eof() {
                    if let Some(arg) = p.parse_expr() {
                        args.push(arg);
                    } else {
                        p.sync_to_delim_or_comma(TokenKind::RParen);
                    }
                    if p.eat(TokenKind::Comma).is_none() {
                        break;
                    }
                }
                let close = p.expect_closing(open.span, "argument list `(`", TokenKind::RParen);
                let end_span = close.map_or_else(|| p.prev_span(), |c| c.span);
                (args, end_span)
            },
        )
    }

    fn parse_disclose_expr(&mut self) -> Option<Spanned<Expr>> {
        let kw = self.bump(); // 'disclose'
        let open = self.expect(TokenKind::LParen)?;
        let inner = self.parse_expr();
        let close = self.expect_closing(open.span, "`disclose(`", TokenKind::RParen);
        let expr = inner?;
        let span = close.map_or_else(|| self.span_from(kw.span), |c| kw.span.union(c.span));
        Some(Spanned::new(
            Expr::Disclose {
                expr: Box::new(expr),
            },
            span,
        ))
    }

    fn parse_effectful_call_expr(&mut self, kind: EffectfulCallKind) -> Option<Spanned<Expr>> {
        let kw = self.bump();
        let name_start = self.peek_span();
        let scoped = self.parse_scoped_name()?;
        let callee_span = self.span_from(name_start);
        let callee_name = scoped.last().map(|i| i.name.clone());
        let callee = Box::new(Spanned::new(Expr::ScopedName(scoped), callee_span));
        let (args, close_span) = self.parse_call_arguments(callee_name);
        let span = kw.span.union(close_span);
        let node = match kind {
            EffectfulCallKind::Emit => Expr::Emit { callee, args },
            EffectfulCallKind::Raise => Expr::Raise { callee, args },
            EffectfulCallKind::Runtime => Expr::Runtime { callee, args },
        };
        Some(Spanned::new(node, span))
    }

    fn parse_yield_expr(&mut self) -> Option<Spanned<Expr>> {
        let kw = self.bump(); // 'yield'
        let Some(open) = self.expect(TokenKind::LParen) else {
            return Some(Spanned::new(Expr::Yield { abis: Vec::new() }, kw.span));
        };
        let mut abis = Vec::new();
        while !self.at(TokenKind::RParen) && !self.at_eof() {
            if let Some(ident) = self.expect_ident() {
                abis.push(ident);
            } else {
                self.sync_to_delim_or_comma(TokenKind::RParen);
            }
            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }
        let close = self.expect_closing(open.span, "`yield(`", TokenKind::RParen);
        let span = close.map_or_else(|| self.span_from(kw.span), |c| kw.span.union(c.span));
        Some(Spanned::new(Expr::Yield { abis }, span))
    }

    fn parse_if_expr(&mut self) -> Option<Spanned<Expr>> {
        let kw = self.bump(); // 'if'
        self.with_context(
            ParseContext::IfExpr {
                keyword_span: kw.span,
            },
            |p| {
                let cond = p.parse_if_condition(kw.span)?;
                let body = p.parse_block()?;
                let mut branches = vec![(cond, body)];
                let mut else_branch = None;

                while p.eat(TokenKind::KwElse).is_some() {
                    if let Some(elif_kw) = p.eat(TokenKind::KwIf) {
                        let cond = p.parse_if_condition(elif_kw.span)?;
                        let body = p.parse_block()?;
                        branches.push((cond, body));
                    } else {
                        let block = p.parse_block()?;
                        else_branch = Some(Box::new(block));
                        break;
                    }
                }

                let span = p.span_from(kw.span);
                Some(Spanned::new(
                    Expr::If {
                        branches,
                        else_branch,
                    },
                    span,
                ))
            },
        )
    }

    fn parse_if_condition(&mut self, kw_span: Span) -> Option<IfCondition> {
        // `if ident is AbiName`
        if self.at(TokenKind::Ident) && self.peek_nth(1) == TokenKind::KwIs {
            let name = self.expect_ident()?;
            self.bump(); // 'is'
            let abi_name = self.expect_ident()?;
            return Some(IfCondition::Is { name, abi_name });
        }

        // `if (expr)`
        if let Some(open) = self.eat(TokenKind::LParen) {
            let expr = self.parse_expr();
            self.expect_closing(open.span, "`if (`", TokenKind::RParen);
            return expr.map(IfCondition::Bool);
        }

        // Elm-style recovery for Rust-style `if x == 1 { ... }` without parentheses.
        let cond_start = self.peek_span();
        if let Some(expr) = self.parse_expr_no_struct() {
            self.error(ParseError::missing_condition_parens(
                "if", kw_span, expr.span,
            ));
            Some(IfCondition::Bool(expr))
        } else {
            self.error(ParseError::missing_condition_parens(
                "if", kw_span, cond_start,
            ));
            None
        }
    }

    fn parse_match_expr(&mut self) -> Option<Spanned<Expr>> {
        let kw = self.bump(); // 'match'
        self.with_context(
            ParseContext::MatchExpr {
                keyword_span: kw.span,
            },
            |p| {
                // D2: Disallow bare struct literals in match scrutinees so `match x {}`
                // cleanly disambiguates to an empty match.
                let scrutinee = p.parse_expr_no_struct()?;
                let open = p.expect(TokenKind::LBrace)?;

                let mut arms = Vec::new();
                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    // Elm-style hint when someone writes `match Point { x: 1 } { ... }`.
                    if p.at(TokenKind::Ident) && p.peek_nth(1) == TokenKind::Colon {
                        let field_span = p.peek_span().union(p.tokens[p.pos + 1].span);
                        p.error(ParseError::match_struct_literal_hint(kw.span, field_span));
                        p.sync_to_rbrace();
                        let _ = p.eat(TokenKind::RBrace);
                        // If the user wrote the actual match arms `{ ... }` right after
                        // the struct literal, skip over them too so we don't emit a
                        // cascading error on the match arms.
                        if p.eat(TokenKind::LBrace).is_some() {
                            p.sync_to_rbrace();
                        }
                        break;
                    }

                    let arm_start = p.peek_span();
                    let Some(pattern) = p.parse_pattern() else {
                        p.sync_to_delim_or_comma(TokenKind::RBrace);
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                        continue;
                    };
                    if p.expect(TokenKind::FatArrow).is_none() {
                        p.sync_to_delim_or_comma(TokenKind::RBrace);
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                        continue;
                    }
                    let Some(body) = p.parse_block() else {
                        p.sync_to_delim_or_comma(TokenKind::RBrace);
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                        continue;
                    };
                    let arm_span = arm_start.union(body.span);
                    arms.push(MatchArm {
                        pattern,
                        body,
                        span: arm_span,
                    });

                    if p.eat(TokenKind::Comma).is_none() {
                        break;
                    }
                }

                let close = p.expect_closing(open.span, "`match` body `{`", TokenKind::RBrace);
                let span = close.map_or_else(|| p.span_from(kw.span), |c| kw.span.union(c.span));
                Some(Spanned::new(
                    Expr::Match {
                        scrutinee: Box::new(scrutinee),
                        arms,
                    },
                    span,
                ))
            },
        )
    }
}

enum EffectfulCallKind {
    Emit,
    Raise,
    Runtime,
}
