use starstream_types::{
    AbiDef, AbiMethodDecl, AbiPart, EffectDef, EventDef, FunctionDef, FunctionExport,
    FunctionParam, Span, TokenDef, TokenGlobal, TokenPart, UtxoDef, UtxoGlobal, UtxoPart,
    ast::{
        Definition, EnumDef, EnumVariant, EnumVariantPayload, ImportDef, ImportItems,
        ImportNamedItem, ImportSource, Spanned, StructDef, StructField, TestDef, TypeAnnotation,
    },
};

use super::{
    Parser,
    error::{ParseContext, ParseError},
    token::TokenKind,
};

impl Parser<'_> {
    pub(crate) fn parse_definition(&mut self) -> Option<Spanned<Definition>> {
        let start = self.peek_span();
        let def = match self.peek() {
            TokenKind::KwImport => self.parse_import_def().map(Definition::Import),
            TokenKind::KwFn => self.parse_function_def(None).map(Definition::Function),
            TokenKind::KwStruct => self.parse_struct_def().map(Definition::Struct),
            TokenKind::KwEnum => self.parse_enum_def().map(Definition::Enum),
            TokenKind::KwAbi => self.parse_abi_def().map(Definition::Abi),
            TokenKind::KwPub => {
                let pub_tok = self.bump();
                self.error(ParseError::pub_fn_wrong_place(
                    pub_tok.span,
                    "at the top level",
                    "Use `script fn` for an exported entry point, or plain `fn` for a module helper.",
                ));
                if self.at(TokenKind::KwFn) {
                    self.parse_function_def(None).map(Definition::Function)
                } else {
                    None
                }
            }
            TokenKind::Ident => match self.peek_text() {
                "contract" => self.parse_contract_def().map(|()| Definition::Contract),
                "script" => {
                    self.bump();
                    self.parse_function_def(Some(FunctionExport::Script))
                        .map(Definition::Function)
                }
                "utxo" => self.parse_utxo_def().map(Definition::Utxo),
                "token" => self.parse_token_def().map(Definition::Token),
                "test" => self.parse_test_def().map(Definition::Test),
                _ => {
                    self.error_unexpected(
                        "a top-level definition (`contract`, `import`, `fn`, `script fn`, `struct`, `enum`, `utxo`, `token`, `abi`, or `test`)",
                    );
                    None
                }
            },
            _ => {
                self.error_unexpected(
                    "a top-level definition (`contract`, `import`, `fn`, `script fn`, `struct`, `enum`, `utxo`, `token`, `abi`, or `test`)",
                );
                None
            }
        }?;
        let span = self.span_from(start);
        Some(Spanned::new(def, span))
    }

    // ------------------------------------------------------------------------
    // contract;

    fn parse_contract_def(&mut self) -> Option<()> {
        self.bump(); // 'contract'
        self.expect_semicolon();
        Some(())
    }

    // ------------------------------------------------------------------------
    // import

    fn parse_import_def(&mut self) -> Option<ImportDef> {
        let kw = self.bump(); // 'import'
        self.with_context(
            ParseContext::Import {
                keyword_span: kw.span,
            },
            |p| {
                let items = if let Some(open) = p.eat(TokenKind::LBrace) {
                    let mut named = Vec::new();
                    while !p.at(TokenKind::RBrace) && !p.at_eof() {
                        if let Some(imported) = p.expect_ident() {
                            let local = if p.eat(TokenKind::KwAs).is_some() {
                                p.expect_ident().unwrap_or_else(|| imported.clone())
                            } else {
                                imported.clone()
                            };
                            named.push(ImportNamedItem { imported, local });
                        } else {
                            p.sync_to_delim_or_comma(TokenKind::RBrace);
                        }
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                    }
                    p.expect_closing(open.span, "import list `{`", TokenKind::RBrace);
                    ImportItems::Named(named)
                } else {
                    ImportItems::Namespace(p.expect_ident()?)
                };

                p.expect(TokenKind::KwFrom)?;

                let from = if p.at(TokenKind::String) {
                    ImportSource::Path(p.parse_string_literal()?)
                } else {
                    let namespace = p.expect_ident()?;
                    p.expect(TokenKind::Colon)?;
                    let package = p.expect_ident()?;
                    let interface = if p.eat(TokenKind::Slash).is_some() {
                        Some(p.expect_ident()?)
                    } else {
                        None
                    };
                    ImportSource::Wit {
                        namespace,
                        package,
                        interface,
                    }
                };

                p.expect_semicolon();
                Some(ImportDef { items, from })
            },
        )
    }

    // ------------------------------------------------------------------------
    // fn

    fn parse_function_def(&mut self, export: Option<FunctionExport>) -> Option<FunctionDef> {
        let kw = self.expect(TokenKind::KwFn)?;
        self.with_context(
            ParseContext::Function {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::Function {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let params = p.parse_param_list(
                    &format!("function `{}`", name.name),
                    ParamPubPolicy::Optional,
                );
                let return_type = p.parse_optional_return_type();
                let body = p.parse_block()?;
                Some(FunctionDef {
                    export,
                    name,
                    params,
                    return_type,
                    body,
                })
            },
        )
    }

    fn parse_optional_return_type(&mut self) -> Option<TypeAnnotation> {
        if self.eat(TokenKind::Arrow).is_some() {
            self.parse_type_annotation()
        } else {
            None
        }
    }

    fn parse_param_list(&mut self, owner: &str, pub_policy: ParamPubPolicy) -> Vec<FunctionParam> {
        let Some(open) = self.expect(TokenKind::LParen) else {
            return Vec::new();
        };
        self.with_context(
            ParseContext::ParameterList {
                owner: owner.to_string(),
                open_paren: open.span,
            },
            |p| {
                let mut params = Vec::new();
                while !p.at(TokenKind::RParen) && !p.at_eof() {
                    let has_pub = p.eat(TokenKind::KwPub).is_some();
                    let Some(name) = p.expect_ident() else {
                        p.sync_to_delim_or_comma(TokenKind::RParen);
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                        continue;
                    };
                    let public = match pub_policy {
                        ParamPubPolicy::Optional => has_pub,
                        ParamPubPolicy::RequiredEvent(event_name) => {
                            if !has_pub {
                                // D11: Event parameters must explicitly carry `pub`.
                                p.error(ParseError::event_param_missing_pub(
                                    event_name, &name.name, name.span,
                                ));
                            }
                            true
                        }
                    };
                    if p.expect(TokenKind::Colon).is_none() {
                        p.sync_to_delim_or_comma(TokenKind::RParen);
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                        continue;
                    }
                    if let Some(ty) = p.parse_type_annotation() {
                        params.push(FunctionParam { public, name, ty });
                    } else {
                        p.sync_to_delim_or_comma(TokenKind::RParen);
                    }
                    if p.eat(TokenKind::Comma).is_none() {
                        break;
                    }
                }
                p.expect_closing(open.span, "parameter list `(`", TokenKind::RParen);
                params
            },
        )
    }

    // ------------------------------------------------------------------------
    // struct (D7: non-empty)

    fn parse_struct_def(&mut self) -> Option<StructDef> {
        let kw = self.bump(); // 'struct'
        self.with_context(
            ParseContext::StructDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::StructDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let open = p.expect(TokenKind::LBrace)?;
                let fields = p.parse_struct_fields();
                let close = p.expect_closing(open.span, "`struct` body `{`", TokenKind::RBrace);
                if fields.is_empty() {
                    let braces_span =
                        close.map_or_else(|| p.span_from(open.span), |c| open.span.union(c.span));
                    p.error(ParseError::empty_struct(&name.name, braces_span));
                }
                Some(StructDef { name, fields })
            },
        )
    }

    fn parse_struct_fields(&mut self) -> Vec<StructField> {
        let mut fields = Vec::new();
        while !self.at(TokenKind::RBrace) && !self.at_eof() {
            let field_start = self.peek_span();
            let Some(name) = self.expect_ident() else {
                self.sync_to_delim_or_comma(TokenKind::RBrace);
                if self.eat(TokenKind::Comma).is_none() {
                    break;
                }
                continue;
            };
            if self.expect(TokenKind::Colon).is_none() {
                self.sync_to_delim_or_comma(TokenKind::RBrace);
                if self.eat(TokenKind::Comma).is_none() {
                    break;
                }
                continue;
            }
            if let Some(ty) = self.parse_type_annotation() {
                let span = self.span_from(field_start);
                fields.push(StructField { name, ty, span });
            } else {
                self.sync_to_delim_or_comma(TokenKind::RBrace);
            }
            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }
        fields
    }

    // ------------------------------------------------------------------------
    // enum (D7: non-empty enum and non-empty variant payloads)

    fn parse_enum_def(&mut self) -> Option<EnumDef> {
        let kw = self.bump(); // 'enum'
        self.with_context(
            ParseContext::EnumDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::EnumDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let open = p.expect(TokenKind::LBrace)?;
                let mut variants = Vec::new();

                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let var_start = p.peek_span();
                    let Some(var_name) = p.expect_ident() else {
                        p.sync_to_delim_or_comma(TokenKind::RBrace);
                        if p.eat(TokenKind::Comma).is_none() {
                            break;
                        }
                        continue;
                    };

                    let payload = if let Some(lparen) = p.eat(TokenKind::LParen) {
                        let mut types = Vec::new();
                        while !p.at(TokenKind::RParen) && !p.at_eof() {
                            if let Some(ty) = p.parse_type_annotation() {
                                types.push(ty);
                            } else {
                                p.sync_to_delim_or_comma(TokenKind::RParen);
                            }
                            if p.eat(TokenKind::Comma).is_none() {
                                break;
                            }
                        }
                        let close =
                            p.expect_closing(lparen.span, "variant payload `(`", TokenKind::RParen);
                        if types.is_empty() {
                            let payload_span = close.map_or_else(
                                || p.span_from(lparen.span),
                                |c| lparen.span.union(c.span),
                            );
                            p.error(ParseError::empty_variant_payload(
                                &var_name.name,
                                payload_span,
                                true,
                            ));
                        }
                        EnumVariantPayload::Tuple(types)
                    } else if let Some(lbrace) = p.eat(TokenKind::LBrace) {
                        let fields = p.parse_struct_fields();
                        let close =
                            p.expect_closing(lbrace.span, "variant payload `{`", TokenKind::RBrace);
                        if fields.is_empty() {
                            let payload_span = close.map_or_else(
                                || p.span_from(lbrace.span),
                                |c| lbrace.span.union(c.span),
                            );
                            p.error(ParseError::empty_variant_payload(
                                &var_name.name,
                                payload_span,
                                false,
                            ));
                        }
                        EnumVariantPayload::Struct(fields)
                    } else {
                        EnumVariantPayload::Unit
                    };

                    let span = p.span_from(var_start);
                    variants.push(EnumVariant {
                        name: var_name,
                        payload,
                        span,
                    });

                    if p.eat(TokenKind::Comma).is_none() {
                        break;
                    }
                }

                let close = p.expect_closing(open.span, "`enum` body `{`", TokenKind::RBrace);
                if variants.is_empty() {
                    let braces_span =
                        close.map_or_else(|| p.span_from(open.span), |c| open.span.union(c.span));
                    p.error(ParseError::empty_enum(&name.name, braces_span));
                }

                Some(EnumDef { name, variants })
            },
        )
    }

    // ------------------------------------------------------------------------
    // utxo (D6: at most one storage block)

    fn parse_utxo_def(&mut self) -> Option<UtxoDef> {
        let kw = self.bump(); // 'utxo'
        self.with_context(
            ParseContext::UtxoDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::UtxoDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let open = p.expect(TokenKind::LBrace)?;
                let mut parts = Vec::new();
                let mut first_storage: Option<Span> = None;

                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    if p.at_contextual("storage") {
                        let storage_kw = p.bump();
                        if let Some(first) = first_storage {
                            p.error(ParseError::duplicate_storage_block(
                                "utxo",
                                &name.name,
                                first,
                                storage_kw.span,
                            ));
                        } else {
                            first_storage = Some(storage_kw.span);
                        }
                        if let Some(globals) = p.parse_utxo_storage_body(storage_kw.span) {
                            parts.push(UtxoPart::Storage(globals));
                        }
                    } else if p.at_contextual("impl") {
                        if let Some((abi, methods)) = p.parse_abi_impl_block() {
                            parts.push(UtxoPart::AbiImpl {
                                abi,
                                parts: methods,
                            });
                        }
                    } else if p.at_contextual("main") {
                        let main_kw = p.bump();
                        if let Some(pub_tok) = p.eat(TokenKind::KwPub) {
                            p.error(ParseError::pub_fn_wrong_place(
                                main_kw.span.union(pub_tok.span),
                                "on a `main fn` constructor",
                                "Remove `pub`; write `main fn name(...) { ... }`.",
                            ));
                        }
                        if let Some(func) = p.parse_function_def(Some(FunctionExport::UtxoMain)) {
                            parts.push(UtxoPart::Function(Box::new(func)));
                        }
                    } else if let Some(pub_tok) = p.eat(TokenKind::KwPub) {
                        if let Some(main_kw) = p.eat_contextual("main") {
                            p.error(ParseError::pub_fn_wrong_place(
                                pub_tok.span.union(main_kw.span),
                                "on a `main fn` constructor",
                                "Remove `pub`; write `main fn name(...) { ... }`.",
                            ));
                            if let Some(func) = p.parse_function_def(Some(FunctionExport::UtxoMain))
                            {
                                parts.push(UtxoPart::Function(Box::new(func)));
                            }
                        } else if let Some(func) =
                            p.parse_function_def(Some(FunctionExport::UtxoPublic))
                        {
                            parts.push(UtxoPart::Function(Box::new(func)));
                        }
                    } else if p.at(TokenKind::KwFn) {
                        if let Some(func) = p.parse_function_def(None) {
                            parts.push(UtxoPart::Function(Box::new(func)));
                        }
                    } else {
                        p.error_unexpected(
                            "a `utxo` member (`storage`, `main fn`, `pub fn`, `fn`, or `impl`)",
                        );
                        p.sync_to_member_or_rbrace();
                    }

                    if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                        p.bump();
                    }
                }

                p.expect_closing(open.span, "`utxo` body `{`", TokenKind::RBrace);
                Some(UtxoDef { name, parts })
            },
        )
    }

    fn parse_utxo_storage_body(&mut self, storage_kw: Span) -> Option<Vec<UtxoGlobal>> {
        self.with_context(
            ParseContext::StorageBlock {
                keyword_span: storage_kw,
            },
            |p| {
                let open = p.expect(TokenKind::LBrace)?;
                let mut globals = Vec::new();
                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    if p.expect(TokenKind::KwLet).is_none() || p.expect(TokenKind::KwMut).is_none()
                    {
                        p.sync_to_stmt_end();
                        if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                            p.bump();
                        }
                        continue;
                    }
                    let Some(name) = p.expect_ident() else {
                        p.sync_to_stmt_end();
                        continue;
                    };
                    if p.expect(TokenKind::Colon).is_none() {
                        p.sync_to_stmt_end();
                        continue;
                    }
                    let Some(ty) = p.parse_type_annotation() else {
                        p.sync_to_stmt_end();
                        continue;
                    };
                    p.expect_semicolon();
                    globals.push(UtxoGlobal { name, ty });
                }
                p.expect_closing(open.span, "`storage` block `{`", TokenKind::RBrace);
                Some(globals)
            },
        )
    }

    // ------------------------------------------------------------------------
    // token (D6: at most one storage block)

    fn parse_token_def(&mut self) -> Option<TokenDef> {
        let kw = self.bump(); // 'token'
        self.with_context(
            ParseContext::TokenDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::TokenDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let open = p.expect(TokenKind::LBrace)?;
                let mut parts = Vec::new();
                let mut first_storage: Option<Span> = None;

                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    if p.at_contextual("storage") {
                        let storage_kw = p.bump();
                        if let Some(first) = first_storage {
                            p.error(ParseError::duplicate_storage_block(
                                "token",
                                &name.name,
                                first,
                                storage_kw.span,
                            ));
                        } else {
                            first_storage = Some(storage_kw.span);
                        }
                        if let Some(globals) = p.parse_token_storage_body(storage_kw.span) {
                            parts.push(TokenPart::Storage(globals));
                        }
                    } else if p.at_contextual("impl") {
                        if let Some((abi, methods)) = p.parse_abi_impl_block() {
                            parts.push(TokenPart::AbiImpl {
                                abi,
                                parts: methods,
                            });
                        }
                    } else if p.at_contextual("mint") {
                        p.bump();
                        if let Some(func) = p.parse_function_def(Some(FunctionExport::TokenMint)) {
                            parts.push(TokenPart::Function(Box::new(func)));
                        }
                    } else if p.at_contextual("burn") {
                        p.bump();
                        if let Some(func) = p.parse_function_def(Some(FunctionExport::TokenBurn)) {
                            parts.push(TokenPart::Function(Box::new(func)));
                        }
                    } else if let Some(pub_tok) = p.eat(TokenKind::KwPub) {
                        p.error(ParseError::pub_fn_wrong_place(
                            pub_tok.span,
                            "inside a `token` definition",
                            "Token definitions support `mint fn`, `burn fn`, `impl Abi { ... }`, or plain helper `fn`.",
                        ));
                        if p.at(TokenKind::KwFn)
                            && let Some(func) = p.parse_function_def(None)
                        {
                            parts.push(TokenPart::Function(Box::new(func)));
                        }
                    } else if p.at(TokenKind::KwFn) {
                        if let Some(func) = p.parse_function_def(None) {
                            parts.push(TokenPart::Function(Box::new(func)));
                        }
                    } else {
                        p.error_unexpected(
                            "a `token` member (`storage`, `mint fn`, `burn fn`, `fn`, or `impl`)",
                        );
                        p.sync_to_member_or_rbrace();
                    }

                    if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                        p.bump();
                    }
                }

                p.expect_closing(open.span, "`token` body `{`", TokenKind::RBrace);
                Some(TokenDef { name, parts })
            },
        )
    }

    fn parse_token_storage_body(&mut self, storage_kw: Span) -> Option<Vec<TokenGlobal>> {
        self.with_context(
            ParseContext::StorageBlock {
                keyword_span: storage_kw,
            },
            |p| {
                let open = p.expect(TokenKind::LBrace)?;
                let mut globals = Vec::new();
                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    let indexed = p.eat_contextual("indexed").is_some();
                    if p.expect(TokenKind::KwLet).is_none() || p.expect(TokenKind::KwMut).is_none()
                    {
                        p.sync_to_stmt_end();
                        if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                            p.bump();
                        }
                        continue;
                    }
                    let Some(name) = p.expect_ident() else {
                        p.sync_to_stmt_end();
                        continue;
                    };
                    if p.expect(TokenKind::Colon).is_none() {
                        p.sync_to_stmt_end();
                        continue;
                    }
                    let Some(ty) = p.parse_type_annotation() else {
                        p.sync_to_stmt_end();
                        continue;
                    };
                    p.expect_semicolon();
                    globals.push(TokenGlobal { indexed, name, ty });
                }
                p.expect_closing(open.span, "`storage` block `{`", TokenKind::RBrace);
                Some(globals)
            },
        )
    }

    fn parse_abi_impl_block(&mut self) -> Option<(starstream_types::Identifier, Vec<FunctionDef>)> {
        let kw = self.bump(); // 'impl'
        self.with_context(
            ParseContext::AbiImpl {
                abi_name: None,
                keyword_span: kw.span,
            },
            |p| {
                let abi = p.expect_ident()?;
                p.update_context(ParseContext::AbiImpl {
                    abi_name: Some(abi.name.clone()),
                    keyword_span: kw.span,
                });
                let open = p.expect(TokenKind::LBrace)?;
                let mut methods = Vec::new();

                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    if let Some(pub_tok) = p.eat(TokenKind::KwPub) {
                        p.error(ParseError::pub_fn_wrong_place(
                            pub_tok.span,
                            "inside an `impl` block",
                            "ABI implementation methods are already exposed through the ABI; write `fn name(...) { ... }` without `pub`.",
                        ));
                    }
                    if p.at(TokenKind::KwFn) {
                        if let Some(func) = p.parse_function_def(None) {
                            methods.push(func);
                        }
                    } else {
                        p.error_unexpected("a method definition (`fn ...`)");
                        p.sync_to_member_or_rbrace();
                    }
                    if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                        p.bump();
                    }
                }

                p.expect_closing(open.span, "`impl` block `{`", TokenKind::RBrace);
                Some((abi, methods))
            },
        )
    }

    // ------------------------------------------------------------------------
    // abi (D11: mandatory `pub` on event params, optional `pub` on fn decl params)

    fn parse_abi_def(&mut self) -> Option<AbiDef> {
        let kw = self.bump(); // 'abi'
        self.with_context(
            ParseContext::AbiDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::AbiDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let open = p.expect(TokenKind::LBrace)?;
                let mut parts = Vec::new();

                while !p.at(TokenKind::RBrace) && !p.at_eof() {
                    let before = p.pos;
                    if p.at_contextual("event") {
                        if let Some(ev) = p.parse_event_def() {
                            parts.push(AbiPart::Event(ev));
                        }
                    } else if p.at_contextual("effect") {
                        if let Some(eff) = p.parse_effect_def() {
                            parts.push(AbiPart::Effect(eff));
                        }
                    } else if let Some(pub_tok) = p.eat(TokenKind::KwPub) {
                        p.error(ParseError::pub_fn_wrong_place(
                            pub_tok.span,
                            "inside an `abi` definition",
                            "ABI declarations don't use `pub` on `fn`; write `fn name(...);`.",
                        ));
                        if p.at(TokenKind::KwFn)
                            && let Some(decl) = p.parse_abi_method_decl()
                        {
                            parts.push(AbiPart::FnDecl(decl));
                        }
                    } else if p.at(TokenKind::KwFn) {
                        if let Some(decl) = p.parse_abi_method_decl() {
                            parts.push(AbiPart::FnDecl(decl));
                        }
                    } else {
                        p.error_unexpected("an `abi` member (`event`, `effect`, or `fn`)");
                        p.sync_to_member_or_rbrace();
                    }

                    if p.pos == before && !p.at(TokenKind::RBrace) && !p.at_eof() {
                        p.bump();
                    }
                }

                p.expect_closing(open.span, "`abi` body `{`", TokenKind::RBrace);
                Some(AbiDef { name, parts })
            },
        )
    }

    fn parse_event_def(&mut self) -> Option<EventDef> {
        let kw = self.bump(); // 'event'
        self.with_context(
            ParseContext::EventDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::EventDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let params = p.parse_param_list(
                    &format!("`event {}`", name.name),
                    ParamPubPolicy::RequiredEvent(&name.name),
                );
                p.expect_semicolon();
                let span = p.span_from(kw.span);
                Some(EventDef { name, params, span })
            },
        )
    }

    fn parse_effect_def(&mut self) -> Option<EffectDef> {
        let kw = self.bump(); // 'effect'
        self.with_context(
            ParseContext::EffectDef {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::EffectDef {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                let params = p
                    .parse_param_list(&format!("`effect {}`", name.name), ParamPubPolicy::Optional);
                let return_type = p.parse_optional_return_type();
                p.expect_semicolon();
                let span = p.span_from(kw.span);
                Some(EffectDef {
                    name,
                    params,
                    return_type,
                    span,
                })
            },
        )
    }

    fn parse_abi_method_decl(&mut self) -> Option<AbiMethodDecl> {
        let kw = self.bump(); // 'fn'
        self.with_context(
            ParseContext::AbiMethodDecl {
                name: None,
                keyword_span: kw.span,
            },
            |p| {
                let name = p.expect_ident()?;
                p.update_context(ParseContext::AbiMethodDecl {
                    name: Some(name.name.clone()),
                    keyword_span: kw.span,
                });
                // D11: ABI method declarations accept optional `pub` on parameters.
                let params = p.parse_param_list(
                    &format!("ABI method `{}`", name.name),
                    ParamPubPolicy::Optional,
                );
                let return_type = p.parse_optional_return_type();
                if p.at(TokenKind::LBrace) {
                    let brace = p.peek_span();
                    p.error(ParseError::abi_method_has_body(&name.name, brace));
                    let _ = p.parse_block();
                } else {
                    p.expect_semicolon();
                }
                let span = p.span_from(kw.span);
                Some(AbiMethodDecl {
                    name,
                    params,
                    return_type,
                    span,
                })
            },
        )
    }

    // ------------------------------------------------------------------------
    // test

    fn parse_test_def(&mut self) -> Option<TestDef> {
        let kw = self.bump(); // 'test'
        self.with_context(
            ParseContext::TestDef {
                keyword_span: kw.span,
            },
            |p| {
                let description = if p.at(TokenKind::String) {
                    p.parse_string_literal()
                } else {
                    None
                };
                let body = p.parse_block()?;
                Some(TestDef { description, body })
            },
        )
    }

    // ------------------------------------------------------------------------
    // Member-level recovery inside utxo / token / abi / impl

    fn sync_to_member_or_rbrace(&mut self) {
        self.recovering = true;
        let mut brace_depth = 0usize;
        while !self.at_eof() {
            if brace_depth == 0 {
                if self.at(TokenKind::RBrace)
                    || self.at(TokenKind::KwFn)
                    || self.at(TokenKind::KwPub)
                    || self.at_contextual("storage")
                    || self.at_contextual("impl")
                    || self.at_contextual("main")
                    || self.at_contextual("mint")
                    || self.at_contextual("burn")
                    || self.at_contextual("event")
                    || self.at_contextual("effect")
                {
                    break;
                }
                if self.at(TokenKind::Semi) {
                    self.bump();
                    break;
                }
            }
            match self.peek() {
                TokenKind::LBrace => brace_depth += 1,
                TokenKind::RBrace => brace_depth = brace_depth.saturating_sub(1),
                _ => {}
            }
            self.bump();
        }
        self.recovering = false;
    }
}

enum ParamPubPolicy<'a> {
    Optional,
    RequiredEvent(&'a str),
}
