//! Regression tests for native parser and typechecker defects uncovered by
//! the Starstream KRS differential parity suites.

use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};

fn assert_parses(source: &str) {
    let output = parse_program(source);
    assert!(
        output.errors().is_empty(),
        "expected source to parse cleanly, got errors {:?}:\n{source}",
        output.errors()
    );
    assert!(output.program().is_some());
}

fn assert_parse_rejected(source: &str) {
    let output = parse_program(source);
    assert!(
        !output.errors().is_empty(),
        "expected source to fail parsing, but it succeeded:\n{source}"
    );
}

#[test]
fn formal_list_comment_placement() {
    let cases = [
        "#!/usr/bin/starstream\n// ^ hypothetical future\nscript fn main(/* no args yet...*/) {}\n",
        "fn documented(x/* colon */: i64) {}",
        "fn documented(/* no arguments */) {}",
        "fn documented(// no arguments\n) {}",
        "fn documented(/* name */ x: i64) {}",
        "fn documented(x:/* type */ i64) {}",
        "fn documented(x: i64/* comma */, y: bool) {}",
        "fn documented(x: i64,/* next */ y: bool) {}",
        "fn documented(x: i64/* close */) {}",
        "fn documented(x: i64,/* trailing */) {}",
        "script fn documented(pub/* name */ x: i64) {}",
        "abi Events { event Logged(/* a */ pub/* b */ id/* c */:/* d */ i64/* e */,/* f */); effect Ping(/* x */); fn act(x/* : */:/* t */ i64/* ) */); }",
    ];
    for source in cases {
        assert_parses(source);
    }
}

#[test]
fn aggregate_comment_placement() {
    let cases = [
        "struct Settings { first: i64 /* before comma */, second: bool }",
        "enum Choice { First /* before comma */, Second(/* t */ i64/* , */,), Third { /* f */ x/* : */:/* t */ i64 /* , */, /* end */ } }",
        "fn record() { Point { /* leading field comment */ x: 1 } }",
        "fn empty_ctor() { Empty { /* no fields */ } }",
    ];
    for source in cases {
        assert_parses(source);
    }

    // D7: Empty structs and enums are rejected as invalid WIT.
    assert_parse_rejected("struct Settings { /* no fields */ }");
    assert_parse_rejected("enum Choice { /* no variants */ }");
}

#[test]
fn unit_type_annotation_spacing_and_generics() {
    assert_parses("fn inspect(value: ( )) {}");
    assert_parses("fn inspect(value: (/* unit */)) {}");
    assert_parse_rejected("fn inspect(value: ()<i64>) {}");
}

#[test]
fn source_file_layout_only_and_shebang() {
    assert_parses("");
    assert_parses(" \n\t");
    assert_parses("// comment\n");
    assert_parses("/* comment */");
    assert_parses("#!starstream\n");
    assert_parses("#!starstream\n ");
    assert_parses("#!starstream\n// comment\n");

    // Unterminated shebang and shebang after leading layout must remain rejected.
    assert_parse_rejected("#!starstream");
    assert_parse_rejected("\n#!starstream\ncontract;");
}

#[test]
fn abi_shadowed_binding_does_not_charge_outer_narrowing() {
    // Same-ABI shadow: calling `x.foo()` on outer `x` (arg 0) and then on an
    // inner shadowed `let x = y;` (narrowed from arg 1) must NOT trigger E0049.
    let same_abi = r"
abi A {
    fn foo() -> i64;
}

script fn run(a: Utxo, b: Utxo) -> i64 {
    if a is A {
        let first = a.foo();
        if b is A {
            let a = b;
            first + a.foo()
        } else {
            first
        }
    } else {
        0
    }
}
";
    let parsed = parse_program(same_abi);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let checked = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    );
    assert!(
        checked.is_ok(),
        "expected same-ABI shadow to typecheck cleanly, got {:?}",
        checked.err()
    );

    // Different-ABI shadow: calling `a.baz()` on inner `B`-typed `a` must NOT
    // debit outer `A`-typed `a` (so calling `a.foo()` afterwards is still valid).
    let diff_abi = r"
abi A {
    fn foo() -> i64;
}

abi B {
    fn baz() -> i64;
}

script fn run(a: Utxo, b: Utxo) -> i64 {
    if a is A {
        let first = if b is B {
            let a = b;
            a.baz()
        } else {
            0
        };
        first + a.foo()
    } else {
        0
    }
}
";
    let parsed = parse_program(diff_abi);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let checked = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    );
    assert!(
        checked.is_ok(),
        "expected different-ABI shadow to typecheck cleanly, got {:?}",
        checked.err()
    );

    // Control: calling the *actual* outer narrowed binding twice still triggers E0049.
    let double_call = r"
abi A {
    fn foo() -> i64;
}

script fn run(a: Utxo, b: Utxo) -> i64 {
    if a is A {
        let first = a.foo();
        if b is A {
            let a = b;
            let _ = a.foo();
        }
        first + a.foo()
    } else {
        0
    }
}
";
    let parsed = parse_program(double_call);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected second call on outer narrowed binding to fail with E0049");
    let rendered: String = err.errors.iter().map(|e| format!("{e}")).collect();
    assert!(
        rendered.contains("only one method call is allowed on narrowed variable"),
        "expected linear method call violation, got: {rendered}"
    );
}

#[test]
fn utxo_abi_conformance_failure_isolates_storage_scope() {
    let source = r"
abi Required {
    fn expected();
}

utxo Holder {
    storage {
        let mut sealed: i64;
    }

    main fn new() {
        sealed = 1;
        yield(Required);
    }

    impl Required {
    }
}

fn leak() -> i64 {
    sealed
}
";
    let parsed = parse_program(source);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected both ABI conformance error and unbound `sealed`");
    let messages: Vec<String> = err.errors.iter().map(|e| format!("{e}")).collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("ABI `Required` has no method named `expected`")),
        "expected ABI conformance error, got: {messages:?}"
    );
    assert!(
        messages.iter().any(|m| m.contains("sealed")),
        "expected unbound `sealed` error after UTXO scope cleanup, got: {messages:?}"
    );
}

#[test]
fn resume_in_utxo_constructor_is_rejected_by_typechecker() {
    let source = r"
utxo Bad {
    main fn new() {
        resume;
    }
}
";
    let parsed = parse_program(source);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected `resume;` in UTXO constructor to fail typechecking");
    let messages: Vec<String> = err.errors.iter().map(|e| format!("{e}")).collect();
    assert!(
        messages.iter().any(|m| m.contains("resume")),
        "expected resume-outside-method error, got: {messages:?}"
    );
}

#[test]
fn d6_duplicate_storage_field_rejected_in_utxo_and_token() {
    let utxo_src = r"
utxo Counter {
    storage {
        let mut count: i64;
        let mut count: bool;
    }
    main fn new() { yield(); }
}
";
    let parsed = parse_program(utxo_src);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected duplicate utxo storage field to fail typechecking");
    assert!(
        err.errors.iter().any(|e| format!("{e}")
            .contains("storage field `count` appears multiple times in utxo `Counter`")),
        "unexpected errors: {:?}",
        err.errors
    );

    let token_src = r"
token Coin {
    storage {
        indexed let mut amount: u64;
        let mut amount: u64;
    }
    mint fn create() {}
    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
";
    let parsed = parse_program(token_src);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected duplicate token storage field to fail typechecking");
    assert!(
        err.errors.iter().any(|e| format!("{e}")
            .contains("storage field `amount` appears multiple times in token `Coin`")),
        "unexpected errors: {:?}",
        err.errors
    );
}

#[test]
fn d11_abi_impl_param_pub_must_match_declaration() {
    // Matching `pub` and private parameters succeed.
    let ok_src = r"
abi Score {
    fn add(pub delta: i64, secret: i64) -> i64;
}

utxo Game {
    storage {
        let mut total: i64;
    }
    main fn new() { yield(Score); }
    impl Score {
        fn add(pub delta: i64, secret: i64) -> i64 {
            total = total + delta;
            secret
        }
    }
}
";
    let parsed = parse_program(ok_src);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect("matching ABI pub modifiers should typecheck");

    // Missing `pub` in impl is rejected.
    let missing_pub = r"
abi Score {
    fn add(pub delta: i64);
}
utxo Game {
    main fn new() { yield(Score); }
    impl Score {
        fn add(delta: i64) {}
    }
}
";
    let parsed = parse_program(missing_pub);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected missing pub in impl to fail");
    assert!(
        err.errors
            .iter()
            .any(|e| format!("{e}").contains("must be marked `pub`")),
        "unexpected errors: {:?}",
        err.errors
    );

    // Unexpected `pub` in impl is rejected.
    let unexpected_pub = r"
abi Score {
    fn add(delta: i64);
}
utxo Game {
    main fn new() { yield(Score); }
    impl Score {
        fn add(pub delta: i64) {}
    }
}
";
    let parsed = parse_program(unexpected_pub);
    assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected unexpected pub in impl to fail");
    assert!(
        err.errors
            .iter()
            .any(|e| format!("{e}").contains("must not be marked `pub`")),
        "unexpected errors: {:?}",
        err.errors
    );
}
