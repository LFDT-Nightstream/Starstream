use starstream_types::{
    EffectHandler, EffectHandlerParam,
    ast::{Block, Expr, Identifier, Spanned, Statement},
};

use super::{
    Parser,
    error::{ParseContext, ParseError},
    token::TokenKind,
};

fn is_block_expr(expr: &Expr) -> bool {
    matches!(expr, Expr::If { .. } | Expr::Match { .. } | Expr::Block(_))
}

impl Parser<'_> {
    pub(crate) fn parse_block(&mut self) -> Option<Block> {
        let open = self.expect(TokenKind::LBrace)?;
        self.with_context(
            ParseContext::Block {
                open_brace: open.span,
            },
            |p| {
                let mut statements = Vec::new();
                let mut tail_expression = None;

                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    match p.parse_block_item() {
                        Some(BlockItem::Statement(stmt)) => statements.push(stmt),
                        Some(BlockItem::TailExpr(expr)) => {
                            tail_expression = Some(expr);
                            break;
                        }
                        None => {
                            p.sync_to_stmt_end();
                            if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                                p.bump();
                            }
                        }
                    }
                }

                let close = p.expect_closing(open.span, "block `{`", TokenKind::RBrace);
                let span =
                    close.map_or_else(|| p.span_from(open.span), |c| open.span.union(c.span));
                Some(Block {
                    statements,
                    tail_expression,
                    span,
                })
            },
        )
    }

    fn parse_block_item(&mut self) -> Option<BlockItem> {
        match self.peek() {
            TokenKind::KwLet
            | TokenKind::KwWhile
            | TokenKind::KwReturn
            | TokenKind::KwResume
            | TokenKind::KwTry => {
                let start = self.peek_span();
                let stmt = self.parse_statement()?;
                let span = self.span_from(start);
                Some(BlockItem::Statement(Spanned::new(stmt, span)))
            }
            _ => {
                let start = self.peek_span();
                let expr = self.parse_expr()?;

                // Assignment: `ident = expr;`
                if self.eat(TokenKind::Eq).is_some() {
                    let target = match expr.node {
                        Expr::ScopedName(mut parts) if parts.len() == 1 => parts.pop().unwrap(),
                        _ => {
                            self.error(ParseError::invalid_assignment_target(expr.span));
                            Identifier::new("_", expr.span)
                        }
                    };
                    let value = self.parse_expr()?;
                    self.expect_semicolon();
                    let span = self.span_from(start);
                    return Some(BlockItem::Statement(Spanned::new(
                        Statement::Assignment { target, value },
                        span,
                    )));
                }

                // Explicit semicolon -> expression statement.
                if self.eat(TokenKind::Semi).is_some() {
                    let span = self.span_from(start);
                    return Some(BlockItem::Statement(Spanned::new(
                        Statement::Expression(expr),
                        span,
                    )));
                }

                // End of block -> tail expression.
                if self.at(TokenKind::RBrace) {
                    return Some(BlockItem::TailExpr(expr));
                }

                // Block-bodied expressions (`if`, `match`, `{ ... }`) can act as
                // statements without a trailing semicolon.
                if is_block_expr(&expr.node) {
                    let span = expr.span;
                    return Some(BlockItem::Statement(Spanned::new(
                        Statement::Expression(expr),
                        span,
                    )));
                }

                // Otherwise a semicolon was forgotten.
                let found = self.found_desc();
                self.error(ParseError::missing_semicolon(expr.span, &found));
                let span = expr.span;
                Some(BlockItem::Statement(Spanned::new(
                    Statement::Expression(expr),
                    span,
                )))
            }
        }
    }

    pub(crate) fn parse_statement(&mut self) -> Option<Statement> {
        match self.peek() {
            TokenKind::KwLet => self.parse_let_statement(),
            TokenKind::KwWhile => self.parse_while_statement(),
            TokenKind::KwReturn => self.parse_return_statement(),
            TokenKind::KwResume => self.parse_resume_statement(),
            TokenKind::KwTry => self.parse_try_with_statement(),
            _ => {
                let expr = self.parse_expr()?;
                if self.eat(TokenKind::Eq).is_some() {
                    let target = match expr.node {
                        Expr::ScopedName(mut parts) if parts.len() == 1 => parts.pop().unwrap(),
                        _ => {
                            self.error(ParseError::invalid_assignment_target(expr.span));
                            Identifier::new("_", expr.span)
                        }
                    };
                    let value = self.parse_expr()?;
                    self.expect_semicolon();
                    Some(Statement::Assignment { target, value })
                } else {
                    if self.eat(TokenKind::Semi).is_none() && !is_block_expr(&expr.node) {
                        let found = self.found_desc();
                        self.error(ParseError::missing_semicolon(expr.span, &found));
                    }
                    Some(Statement::Expression(expr))
                }
            }
        }
    }

    fn parse_let_statement(&mut self) -> Option<Statement> {
        let kw = self.bump(); // 'let'
        self.with_context(
            ParseContext::LetStatement {
                keyword_span: kw.span,
            },
            |p| {
                let mut public = p.eat(TokenKind::KwPub).is_some();
                let mut mutable = p.eat(TokenKind::KwMut).is_some();

                // Elm-style hint for reversed `let mut pub x = ...`.
                if mutable
                    && !public
                    && let Some(pub_tok) = p.eat(TokenKind::KwPub)
                {
                    p.error(ParseError::mut_before_pub(pub_tok.span));
                    public = true;
                }
                // In case someone wrote `let mut pub mut` or similar.
                if !mutable && p.eat(TokenKind::KwMut).is_some() {
                    mutable = true;
                }

                let pattern = p.parse_pattern()?;
                let ty = if p.eat(TokenKind::Colon).is_some() {
                    p.parse_type_annotation()
                } else {
                    None
                };

                p.expect(TokenKind::Eq)?;
                let value = p.parse_expr()?;

                let else_branch = if p.eat(TokenKind::KwElse).is_some() {
                    p.parse_block()
                } else {
                    None
                };

                p.expect_semicolon();
                Some(Statement::VariableDeclaration {
                    public,
                    mutable,
                    pattern,
                    ty,
                    value,
                    else_branch,
                })
            },
        )
    }

    fn parse_while_statement(&mut self) -> Option<Statement> {
        let kw = self.bump(); // 'while'
        self.with_context(
            ParseContext::WhileStatement {
                keyword_span: kw.span,
            },
            |p| {
                let condition = if let Some(open) = p.eat(TokenKind::LParen) {
                    let expr = p.parse_expr();
                    p.expect_closing(open.span, "`while (`", TokenKind::RParen);
                    expr?
                } else {
                    let cond_start = p.peek_span();
                    let expr = p.parse_expr_no_struct()?;
                    p.error(ParseError::missing_condition_parens(
                        "while",
                        kw.span,
                        cond_start.union(expr.span),
                    ));
                    expr
                };
                let body = p.parse_block()?;
                Some(Statement::While { condition, body })
            },
        )
    }

    fn parse_return_statement(&mut self) -> Option<Statement> {
        self.bump(); // 'return'
        if self.eat(TokenKind::Semi).is_some() {
            return Some(Statement::Return(None));
        }
        let expr = self.parse_expr()?;
        self.expect_semicolon();
        Some(Statement::Return(Some(expr)))
    }

    fn parse_resume_statement(&mut self) -> Option<Statement> {
        let kw = self.bump(); // 'resume'
        self.expect_semicolon();
        Some(Statement::Resume { span: kw.span })
    }

    fn parse_try_with_statement(&mut self) -> Option<Statement> {
        let kw = self.bump(); // 'try'
        self.with_context(
            ParseContext::TryWith {
                keyword_span: kw.span,
            },
            |p| {
                let subject = p.parse_block()?;
                let mut effects = Vec::new();

                while let Some(with_kw) = p.eat(TokenKind::KwWith) {
                    p.with_context(
                        ParseContext::WithClause {
                            keyword_span: with_kw.span,
                        },
                        |p| {
                            let Some(effect) = p.parse_scoped_name() else {
                                p.sync_to_stmt_end();
                                return;
                            };
                            let params = p.parse_effect_handler_params();
                            let Some(body) = p.parse_block() else {
                                return;
                            };
                            effects.push(EffectHandler {
                                effect,
                                params,
                                body,
                            });
                        },
                    );
                }

                Some(Statement::TryWith { subject, effects })
            },
        )
    }

    /// B12: Parse effect handler parameters as comma-separated identifiers or `_`.
    fn parse_effect_handler_params(&mut self) -> Vec<EffectHandlerParam> {
        let Some(open) = self.expect(TokenKind::LParen) else {
            return Vec::new();
        };
        let mut params = Vec::new();
        while !self.at(TokenKind::RParen) && !self.at_eof() {
            match self.peek() {
                TokenKind::Underscore => {
                    let tok = self.bump();
                    params.push(EffectHandlerParam::Wildcard { span: tok.span });
                }
                TokenKind::Ident => {
                    // Check if the user tried to write a structured/enum pattern like
                    // `Option::Some(x)` or `Point { x }`.
                    if matches!(
                        self.peek_nth(1),
                        TokenKind::ColonColon | TokenKind::LParen | TokenKind::LBrace
                    ) {
                        let start = self.peek_span();
                        self.sync_to_delim_or_comma(TokenKind::RParen);
                        let span = self.span_from(start);
                        self.error(ParseError::effect_handler_pattern_not_allowed(span));
                    } else {
                        let tok = self.bump();
                        params.push(EffectHandlerParam::Name(Identifier::new(
                            self.text_of(tok.span),
                            tok.span,
                        )));
                    }
                }
                _ => {
                    let start = self.peek_span();
                    self.sync_to_delim_or_comma(TokenKind::RParen);
                    let span = if self.pos > 0 && self.prev_span().end > start.start {
                        self.span_from(start)
                    } else {
                        start
                    };
                    self.error(ParseError::effect_handler_pattern_not_allowed(span));
                }
            }
            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }
        self.expect_closing(
            open.span,
            "effect handler parameter list `(`",
            TokenKind::RParen,
        );
        params
    }
}

#[allow(clippy::large_enum_variant)]
enum BlockItem {
    Statement(Spanned<Statement>),
    TailExpr(Spanned<Expr>),
}
