use indoc::indoc;
use miette::{GraphicalReportHandler, GraphicalTheme, NamedSource, Report};
use starstream_types::{
    AbiPart, Definition, EffectHandlerParam, Expr, Statement,
    ast::{BinaryOp, Pattern},
};

use super::{
    parse_program,
    test_helpers::{
        parse_def_str, parse_expr_str, parse_pattern_str, parse_stmt_str, parse_type_str,
    },
};

/// Render all parse errors for `source` using `miette`'s ASCII graphical theme
/// for deterministic Elm-style diagnostic snapshots.
fn render_parse_errors(source: &str) -> String {
    let output = parse_program(source);
    assert!(
        !output.errors().is_empty(),
        "expected parse errors, but source parsed cleanly:\n{source}"
    );
    assert!(
        output.program().is_none(),
        "expected program to be None when errors are present"
    );

    let handler = GraphicalReportHandler::new_themed(GraphicalTheme::unicode_nocolor());
    let mut rendered = String::new();
    for err in output.errors {
        let report =
            Report::new(err).with_source_code(NamedSource::new("test.star", source.to_string()));
        handler
            .render_report(&mut rendered, report.as_ref())
            .expect("render report");
    }
    rendered
}

macro_rules! assert_parse_error_snapshot {
    ($code:expr) => {{
        let source = indoc! { $code };
        let rendered = render_parse_errors(source);
        insta::with_settings!({
            description => format!("Source:\n\n{source}"),
            omit_expression => true,
            prepend_module_to_snapshot => true,
        }, {
            insta::assert_snapshot!(rendered);
        });
    }};
}

// ============================================================================
// Core grammar coverage (expressions, statements, definitions, types, patterns)

#[test]
fn expression_precedence_and_associativity() {
    let expr = parse_expr_str("1 + 2 * 3 - 4").expect("parses");
    match expr.node {
        Expr::Binary {
            op: BinaryOp::Subtract,
            left,
            ..
        } => match left.node {
            Expr::Binary {
                op: BinaryOp::Add,
                right,
                ..
            } => assert!(matches!(
                right.node,
                Expr::Binary {
                    op: BinaryOp::Multiply,
                    ..
                }
            )),
            other => panic!("expected Add, got {other:?}"),
        },
        other => panic!("expected Subtract, got {other:?}"),
    }

    assert!(parse_expr_str("(1 < 2) && false || true").is_ok());
    assert!(parse_expr_str("a | b ^ c & d << 1 >> 2").is_ok());
    assert!(parse_expr_str("-a.b").is_ok());
    assert!(parse_expr_str("!foo()").is_ok());
    assert!(parse_expr_str("state.position.x").is_ok());
    assert!(parse_expr_str("foo().bar").is_ok());
    assert!(parse_expr_str("obj.method(x, y,)").is_ok());
    assert!(parse_expr_str("(1, (true, ()))").is_ok());
    assert!(parse_expr_str("Point { x: 1, y: 2, }").is_ok());
    assert!(parse_expr_str("if x is MyAbi { 1 } else if (flag) { 2 } else { 3 }").is_ok());
    assert!(parse_expr_str("emit Transfer(a, b)").is_ok());
    assert!(parse_expr_str("raise context::Ask(1)").is_ok());
    assert!(parse_expr_str("runtime context::cardano::blockHeight()").is_ok());
    assert!(parse_expr_str("disclose(x)").is_ok());
    assert!(parse_expr_str("yield(AbiA, AbiB,)").is_ok());
    assert!(parse_expr_str("error").is_ok());
}

#[test]
fn statements_and_keyword_prefix_identifiers() {
    assert!(parse_stmt_str("let answer = 42;").is_ok());
    assert!(parse_stmt_str("let pub mut x: i64 = 1;").is_ok());
    assert!(parse_stmt_str("let Result::Ok(v) = res else { return; };").is_ok());
    assert!(parse_stmt_str("letter = 5;").is_ok());
    assert!(parse_stmt_str("returned;").is_ok());
    assert!(parse_stmt_str("emitter(1);").is_ok());
    assert!(parse_stmt_str("trueish;").is_ok());
    assert!(parse_stmt_str("while (count < 10) { count = count + 1; }").is_ok());
    assert!(parse_stmt_str("return;").is_ok());
    assert!(parse_stmt_str("return flag;").is_ok());
    assert!(parse_stmt_str("resume;").is_ok());
}

#[test]
fn definitions_and_nested_generics() {
    assert!(parse_def_str("contract;").is_ok());
    assert!(parse_def_str("import { a as b, c, } from starstream:std/cardano;").is_ok());
    assert!(parse_def_str("import context from starstream:std;").is_ok());
    assert!(parse_def_str("import math from \"./helpers/math.star\";").is_ok());
    assert!(
        parse_def_str(
            "script fn main(pub x: Option<Option<Result<i64, bool>>>) -> (i64, bool) { (1, true) }"
        )
        .is_ok()
    );
    assert!(parse_def_str("struct Point { x: i64, y: i64, }").is_ok());
    assert!(parse_def_str("enum Shape { Circle(i64), Rect { w: i64, h: i64 }, Unit }").is_ok());
    assert!(parse_def_str("utxo Counter { storage { let mut n: i64; } main fn new() { yield(); } pub fn get() -> i64 { n } impl Abi { fn step() { resume; } } }").is_ok());
    assert!(parse_def_str("token Coin { storage { indexed let mut n: u64; } mint fn m() {} burn fn b() {} impl Token { fn attach(to: Utxo) {} } }").is_ok());
    assert!(parse_def_str("abi Empty {}").is_ok());
    assert!(parse_def_str("test \"basic\" { let x = 1; }").is_ok());
    assert!(parse_def_str("test { let x = 1; }").is_ok());

    assert!(parse_type_str("Option<Option<Option<i64>>>").is_ok());
    assert!(parse_type_str("((), (i64, bool))").is_ok());
}

#[test]
fn integer_radixes_and_string_escapes() {
    assert!(parse_expr_str("0xDeadBeef").is_ok());
    assert!(parse_expr_str("0o755").is_ok());
    assert!(parse_expr_str("0b101010").is_ok());
    assert!(parse_expr_str("7-2").is_ok());
    assert!(parse_def_str("import { x } from \"./a\\nb\\t\\\"c\\\\d.star\";").is_ok());
}

// ============================================================================
// Review Fixes: B8, D1, D2, D3, D6, D7, D8, D11, B12

#[test]
fn b8_comments_between_every_token_pair() {
    let cases = [
        "abi /* c */ Foo /* c */ { /* c */ event /* c */ E(/* c */ pub /* c */ x /* c */ : /* c */ i64 /* c */ ) /* c */ ; /* c */ }",
        "fn f() { try /* c */ {} /* c */ with /* c */ E /* c */ ( /* c */ x /* c */ ) /* c */ {} }",
        "import /* c */ a /* c */ from /* c */ ns /* c */ : /* c */ pkg /* c */ / /* c */ iface /* c */ ;",
        "fn f(x: bool) { while /* c */ ( /* c */ x /* c */ ) /* c */ {} }",
        "contract /* c */ ;",
        "fn f() { let /* c */ pub /* c */ mut /* c */ x /* c */ : /* c */ i64 /* c */ = /* c */ 1 /* c */ ; }",
        "fn f(x: Utxo) { if /* c */ x /* c */ is /* c */ MyAbi /* c */ {} }",
    ];
    for src in cases {
        let out = parse_program(src);
        assert!(
            out.errors().is_empty(),
            "failed on `{src}`: {:?}",
            out.errors()
        );
        assert!(!out.comment_map().all().is_empty());
    }
}

#[test]
fn b8_spaced_unit_literal_in_patterns_and_expressions() {
    assert!(matches!(
        parse_pattern_str("( )"),
        Ok(Pattern::Literal { .. })
    ));
    assert!(matches!(
        parse_pattern_str("(/* unit */)"),
        Ok(Pattern::Literal { .. })
    ));
    assert!(parse_expr_str("( )").is_ok());
    assert!(parse_expr_str("(/* unit */)").is_ok());
}

#[test]
fn b8_underscore_digit_identifiers_and_reserved_wildcard() {
    // `_0`, `_foo`, `__` are valid identifiers everywhere.
    let out = parse_program(indoc! {r#"
        struct _0 { _1: i64 }
        fn __(_0: _0) -> i64 {
            let _2 = _0._1;
            match _2 {
                _3 => { _3 },
            }
        }
    "#});
    assert!(out.errors().is_empty(), "{:?}", out.errors());

    // Option A: standalone `_` is reserved strictly as a wildcard.
    assert!(parse_pattern_str("_").is_ok());
    assert!(parse_def_str("struct _ { x: i64 }").is_err());
    assert!(parse_def_str("enum _ { A }").is_err());
    assert!(parse_pattern_str("_::Empty").is_err());
    assert!(parse_pattern_str("_ { x }").is_err());
    assert!(parse_expr_str("_").is_err());
}

#[test]
fn d1_line_comments_end_at_lf_only() {
    // Bare CR does NOT end a `//` comment: swallows first `contract;`.
    let cr = parse_program("// comment\rcontract;\ncontract;");
    assert!(cr.errors().is_empty(), "{:?}", cr.errors());
    assert_eq!(cr.program().unwrap().definitions.len(), 1);

    // Unicode U+2028 does NOT end a `//` comment: swallows first `contract;`.
    let ls = parse_program("// comment\u{2028}contract;\ncontract;");
    assert!(ls.errors().is_empty(), "{:?}", ls.errors());
    assert_eq!(ls.program().unwrap().definitions.len(), 1);

    // Standard LF ends the comment -> 2 declarations.
    let lf = parse_program("// comment\ncontract;\ncontract;");
    assert!(lf.errors().is_empty(), "{:?}", lf.errors());
    assert_eq!(lf.program().unwrap().definitions.len(), 2);

    // EOF ends a trailing line comment cleanly.
    let eof = parse_program("contract;\n// trailing comment without newline");
    assert!(eof.errors().is_empty(), "{:?}", eof.errors());
    assert_eq!(eof.program().unwrap().definitions.len(), 1);
}

#[test]
fn d2_empty_match_disambiguation() {
    let out = parse_program(indoc! {r#"
        script fn run(x: i64) {
            match x {}
        }
    "#});
    assert!(out.errors().is_empty(), "{:?}", out.errors());

    // Parenthesized struct literal inside match scrutinee is allowed.
    let parenthesized = parse_program(indoc! {r#"
        script fn run() {
            match (Point { x: 1 }) {}
        }
    "#});
    assert!(
        parenthesized.errors().is_empty(),
        "{:?}",
        parenthesized.errors()
    );
}

#[test]
fn d3_shebang_byte_zero_only() {
    let ok = parse_program("#!/usr/bin/env starstream\ncontract;");
    assert!(ok.errors().is_empty(), "{:?}", ok.errors());
    assert!(ok.program().unwrap().shebang.is_some());

    assert!(parse_program(" #!/usr/bin/env starstream\ncontract;").has_errors());
    assert!(parse_program("\n#!/usr/bin/env starstream\ncontract;").has_errors());
    assert!(parse_program("/* c */\n#!/usr/bin/env starstream\ncontract;").has_errors());
    assert!(parse_program("#!/usr/bin/env starstream").has_errors());
}

#[test]
fn d6_reject_repeated_storage_blocks() {
    let utxo = parse_program(indoc! {r#"
        utxo Counter {
            storage { let mut a: i64; }
            storage { let mut b: bool; }
        }
    "#});
    assert_eq!(utxo.errors().len(), 1);

    let token = parse_program(indoc! {r#"
        token Coin {
            storage { let mut a: i64; }
            storage { let mut b: bool; }
        }
    "#});
    assert_eq!(token.errors().len(), 1);
}

#[test]
fn d7_reject_empty_structs_enums_and_variant_payloads() {
    assert!(parse_program("struct Empty {}").has_errors());
    assert!(parse_program("enum Empty {}").has_errors());
    assert!(parse_program("enum E { A() }").has_errors());
    assert!(parse_program("enum E { B {} }").has_errors());
}

#[test]
fn d8_call_target_restrictions() {
    // Allowed: identifier, scoped name, field access, parenthesized forms.
    assert!(parse_expr_str("inc(3)").is_ok());
    assert!(parse_expr_str("(inc)(3)").is_ok());
    assert!(parse_expr_str("((inc))(3)").is_ok());
    assert!(parse_expr_str("Option::Some(3)").is_ok());
    assert!(parse_expr_str("obj.method(3)").is_ok());
    assert!(parse_expr_str("((obj.method))(3)").is_ok());
    assert!(parse_expr_str("make().method(3)").is_ok());

    // Rejected: computed call heads, literals, chained calls.
    assert!(parse_expr_str("({ error; inc })(3)").is_err());
    assert!(parse_expr_str("(if (true) { inc } else { inc })(3)").is_err());
    assert!(parse_expr_str("42(3)").is_err());
    assert!(parse_expr_str("f()(3)").is_err());
}

#[test]
fn d11_event_mandatory_pub_and_abi_fn_optional_pub() {
    // Event params without `pub` are rejected.
    assert!(parse_program("abi E { event Ping(x: i64); }").has_errors());

    // Event params with `pub` and ABI fn params with optional `pub` are accepted.
    let out = parse_program(indoc! {r#"
        abi Score {
            event Finish(pub total: i64);
            fn add(pub delta: i64, secret: i64) -> i64;
        }
    "#});
    assert!(out.errors().is_empty(), "{:?}", out.errors());
    let Definition::Abi(abi) = &out.program().unwrap().definitions[0].node else {
        panic!("expected abi");
    };
    let AbiPart::Event(ev) = &abi.parts[0] else {
        panic!("expected event");
    };
    assert!(ev.params[0].public);
    let AbiPart::FnDecl(method) = &abi.parts[1] else {
        panic!("expected fn decl");
    };
    assert!(method.params[0].public);
    assert!(!method.params[1].public);
}

#[test]
fn b12_effect_handler_identifiers_and_wildcards_only() {
    let stmt =
        parse_stmt_str("try { raise Ask(1, 2); } with Ask(val, _) { val; }").expect("parses");
    let Statement::TryWith { effects, .. } = stmt else {
        panic!("expected TryWith");
    };
    assert_eq!(effects.len(), 1);
    assert!(matches!(&effects[0].params[0], EffectHandlerParam::Name(id) if id.as_str() == "val"));
    assert!(matches!(
        &effects[0].params[1],
        EffectHandlerParam::Wildcard { .. }
    ));

    // Patterns are rejected in effect handler clauses.
    assert!(parse_stmt_str("try {} with Ask(Option::Some(v)) {}").is_err());
    assert!(parse_stmt_str("try {} with Ask(0) {}").is_err());
    assert!(parse_stmt_str("try {} with Ask((a, b)) {}").is_err());
}

// ============================================================================
// Elm-style Diagnostic Snapshots

#[test]
fn diag_missing_if_parens() {
    assert_parse_error_snapshot!(
        r#"
        fn check(x: i64) -> i64 {
            if x == 1 {
                10
            } else {
                20
            }
        }
        "#
    );
}

#[test]
fn diag_match_struct_literal_hint() {
    assert_parse_error_snapshot!(
        r#"
        fn run() {
            match Point { x: 1 } {
                _ => {},
            }
        }
        "#
    );
}

#[test]
fn diag_duplicate_storage_block() {
    assert_parse_error_snapshot!(
        r#"
        utxo Counter {
            storage {
                let mut count: i64;
            }
            storage {
                let mut flag: bool;
            }
        }
        "#
    );
}

#[test]
fn diag_empty_struct_and_enum() {
    assert_parse_error_snapshot!(
        r#"
        struct Empty {}
        enum Never {}
        enum Shape {
            Point(),
            Box {},
        }
        "#
    );
}

#[test]
fn diag_invalid_call_target() {
    assert_parse_error_snapshot!(
        r#"
        script fn run() -> i64 {
            ({ error; inc })(3)
        }
        "#
    );
}

#[test]
fn diag_effect_handler_pattern() {
    assert_parse_error_snapshot!(
        r#"
        fn run() {
            try {
                raise Ask(1);
            } with Ask(Option::Some(v)) {
                v;
            }
        }
        "#
    );
}

#[test]
fn diag_event_missing_pub() {
    assert_parse_error_snapshot!(
        r#"
        abi Events {
            event Transfer(sender: i64, pub to: i64, amount: i64);
        }
        "#
    );
}

#[test]
fn diag_unclosed_delimiter_and_missing_semicolon() {
    assert_parse_error_snapshot!(
        r#"
        fn broken(a: i64) -> i64 {
            let x = a + 1
            foo(x, 2
        }
        "#
    );
}

#[test]
fn diag_lexer_errors() {
    assert_parse_error_snapshot!(
        r#"
        /* leading */
        #!/usr/bin/env starstream
        fn bad() {
            let a = 0b102;
            let b = 0x;
            let c = 1_000;
            let d = +5;
        }
        "#
    );
}

#[test]
fn diag_underscore_and_keyword_as_identifier() {
    assert_parse_error_snapshot!(
        r#"
        struct _ { x: i64 }
        fn match() {}
        "#
    );
}

#[test]
fn diag_abi_method_body_and_pub_fn_top_level() {
    assert_parse_error_snapshot!(
        r#"
        abi Foo {
            fn bar() -> i64 { 1 }
        }
        pub fn baz() {}
        "#
    );
}
