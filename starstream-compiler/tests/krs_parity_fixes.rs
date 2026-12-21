//! Regression tests for native parser and typechecker defects uncovered by
//! the Starstream KRS differential parity suites.

use std::path::Path;

use miette::Diagnostic;
use starstream_compiler::{
    ModuleGraph, TypecheckOptions, parse_program, typecheck_modules, typecheck_program,
};
use starstream_types::{FileSystem, MemoryFs};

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

fn assert_typechecks(source: &str) {
    let parsed = parse_program(source);
    assert!(
        parsed.errors().is_empty(),
        "parse failed:\n{source}\nerrors: {:?}",
        parsed.errors()
    );
    let checked = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    );
    assert!(
        checked.is_ok(),
        "expected program to typecheck, got {:?}:\n{source}",
        checked.err()
    );
}

fn assert_typecheck_err(source: &str, expected_code: &str, expected_substr: &str) {
    let parsed = parse_program(source);
    assert!(
        parsed.errors().is_empty(),
        "parse failed:\n{source}\nerrors: {:?}",
        parsed.errors()
    );
    let err = typecheck_program(
        parsed.program().unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err(&format!(
        "expected typecheck error {expected_code} for:\n{source}"
    ));
    let matched = err.errors.iter().any(|e| {
        let code = e.code().map(|c| c.to_string()).unwrap_or_default();
        let msg = format!("{e}");
        code == expected_code && msg.contains(expected_substr)
    });
    assert!(
        matched,
        "expected error {expected_code} containing `{expected_substr}`, got {:?}:\n{source}",
        err.errors
            .iter()
            .map(|e| (e.code().map(|c| c.to_string()), format!("{e}")))
            .collect::<Vec<_>>()
    );
}

#[test]
fn b1_d4_monomorphic_let_and_let_mut() {
    // B1 (critical soundness): mutating `let mut a = Option::None` at `i64`
    // and reading back as `bool` must be rejected.
    assert_typecheck_err(
        r"
script fn unsound() -> Option<bool> {
    let mut a = Option::None;
    a = Option::Some(7);
    let y: Option<bool> = a;
    y
}
",
        "E0008",
        "expected type `bool`",
    );

    // D4: immutable `let a = Option::None` is constrained at its first instantiation
    // and cannot be reused at an incompatible type.
    assert_typecheck_err(
        r"
script fn dual_use() {
    let a = Option::None;
    let x: Option<i64> = a;
    let y: Option<bool> = a;
}
",
        "E0008",
        "expected type `bool`, found `i64`",
    );

    // Consistent single-type reuse of both `let` and `let mut` succeeds.
    assert_typechecks(
        r"
script fn consistent() -> Option<i64> {
    let a = Option::None;
    let x: Option<i64> = a;
    let y: Option<i64> = a;

    let mut b = Option::None;
    b = Option::Some(7);
    let z: Option<i64> = b;
    z
}
",
    );
}

#[test]
fn b2_freshen_prelude_option_and_result_patterns() {
    // Separate functions matching Option<i64> and Option<bool>, nested
    // Option<Option<bool>>, and multiple Result instantiations must all succeed.
    assert_typechecks(
        r"
fn f(a: Option<i64>) -> i64 {
    match a {
        Option::None => { 0 },
        Option::Some(x) => { x },
    }
}

fn g(b: Option<bool>) -> bool {
    match b {
        Option::None => { false },
        Option::Some(x) => { x },
    }
}

fn nested_option(c: Option<Option<bool>>) -> bool {
    match c {
        Option::None => { false },
        Option::Some(Option::None) => { false },
        Option::Some(Option::Some(flag)) => { flag },
    }
}

fn res_a(r: Result<i64, bool>) -> i64 {
    match r {
        Result::Ok(v) => { v },
        Result::Err(_) => { 0 },
    }
}

fn res_b(r: Result<bool, u8>) -> u8 {
    match r {
        Result::Ok(_) => { 1 },
        Result::Err(code) => { code },
    }
}

fn nested_result(r: Result<Option<i64>, Option<bool>>) -> i64 {
    match r {
        Result::Ok(Option::Some(v)) => { v },
        Result::Ok(Option::None) => { 0 },
        Result::Err(Option::Some(flag)) => { if (flag) { 1 } else { 2 } },
        Result::Err(Option::None) => { 3 },
    }
}
",
    );
}

#[test]
fn d5_duplicate_formal_parameters_rejected() {
    // Function
    assert_typecheck_err(
        r"
fn helper(value: i64, value: bool) -> bool {
    value
}
",
        "E0068",
        "parameter `value` appears multiple times",
    );

    // UTXO constructor (`main fn`)
    assert_typecheck_err(
        r"
utxo Counter {
    main fn new(x: i64, x: i64) {
        yield();
    }
}
",
        "E0068",
        "parameter `x` appears multiple times",
    );

    // UTXO public method
    assert_typecheck_err(
        r"
utxo Counter {
    main fn new() { yield(); }
    pub fn add(a: i64, a: i64) -> i64 { a }
}
",
        "E0068",
        "parameter `a` appears multiple times",
    );

    // ABI method declaration
    assert_typecheck_err(
        r"
abi Score {
    fn add(delta: i64, delta: i64);
}
",
        "E0068",
        "parameter `delta` appears multiple times",
    );

    // Event declaration
    assert_typecheck_err(
        r"
abi Score {
    event Finish(pub total: i64, pub total: i64);
}
",
        "E0068",
        "parameter `total` appears multiple times",
    );

    // Effect declaration
    assert_typecheck_err(
        r"
abi Score {
    effect Ask(v: i64, v: bool);
}
",
        "E0068",
        "parameter `v` appears multiple times",
    );
}

#[test]
fn d9_exhaustive_bounded_integer_match_without_wildcard() {
    // All 256 values of `u8` covered without `_ =>` must succeed.
    let mut arms = String::new();
    for i in 0..=255u16 {
        arms.push_str(&format!("        {i} => {{ {i} }},\n"));
    }
    let full_u8 =
        format!("script fn exhaustive(b: u8) -> u8 {{\n    match b {{\n{arms}    }}\n}}\n");
    assert_typechecks(&full_u8);

    // Adding a `_ =>` after all 256 values are covered must be rejected as unreachable (E0028).
    let with_redundant_wildcard = format!(
        "script fn redundant(b: u8) -> u8 {{\n    match b {{\n{arms}        _ => {{ 0 }},\n    }}\n}}\n"
    );
    assert_typecheck_err(&with_redundant_wildcard, "E0028", "unreachable pattern");

    // Omitting a single value (0..=254) without `_ =>` must fail exhaustiveness (E0027).
    let mut partial_arms = String::new();
    for i in 0..=254u16 {
        partial_arms.push_str(&format!("        {i} => {{ {i} }},\n"));
    }
    let missing_one =
        format!("script fn incomplete(b: u8) -> u8 {{\n    match b {{\n{partial_arms}    }}\n}}\n");
    assert_typecheck_err(&missing_one, "E0027", "non-exhaustive match");

    // Multi-column `(u8, bool)` covering all 256 * 2 combinations succeeds.
    let mut tuple_arms = String::new();
    for i in 0..=255u16 {
        tuple_arms.push_str(&format!("        ({i}, true) => {{ {i} }},\n"));
        tuple_arms.push_str(&format!("        ({i}, false) => {{ {i} }},\n"));
    }
    let full_tuple = format!(
        "script fn exhaustive_pair(b: u8, f: bool) -> u8 {{\n    match (b, f) {{\n{tuple_arms}    }}\n}}\n"
    );
    assert_typechecks(&full_tuple);

    // Multi-column `(u8, bool)` missing `(255, false)` fails with E0027.
    let mut missing_tuple_arms = String::new();
    for i in 0..=255u16 {
        missing_tuple_arms.push_str(&format!("        ({i}, true) => {{ {i} }},\n"));
        if i < 255 {
            missing_tuple_arms.push_str(&format!("        ({i}, false) => {{ {i} }},\n"));
        }
    }
    let missing_tuple = format!(
        "script fn incomplete_pair(b: u8, f: bool) -> u8 {{\n    match (b, f) {{\n{missing_tuple_arms}    }}\n}}\n"
    );
    assert_typecheck_err(&missing_tuple, "E0027", "non-exhaustive match");
}

#[test]
fn d10_bare_pattern_binders_shadow_module_functions() {
    assert_typechecks(
        r"
abi E {
    effect Ask(v: i64) -> i64;
}

fn helper() -> i64 {
    1
}

script fn run(x: i64) -> i64 {
    let helper = x;
    let a = helper;
    let b = match x {
        helper => { helper },
    };
    let (helper2, c) = {
        let (helper, y) = (a, b);
        (helper, y)
    };
    try {
        let _ = raise Ask(c);
    } with Ask(helper) {
        helper + 1
    }
    helper2 + c
}
",
    );
}

#[test]
fn d12_effect_handler_rejects_enclosing_locals_and_storage() {
    // Reading an enclosing local inside `with` is rejected.
    assert_typecheck_err(
        r"
abi E {
    effect Ping() -> i64;
}

script fn run() {
    let count = 1;
    try {
        let _ = raise Ping();
    } with Ping() {
        count + 1
    }
}
",
        "E0069",
        "effect handler cannot access enclosing local variable `count`",
    );

    // Writing an enclosing `let mut` local inside `with` is rejected.
    assert_typecheck_err(
        r"
abi E {
    effect Ping();
}

script fn run() {
    let mut count = 1;
    try {
        count = 2;
        raise Ping();
    } with Ping() {
        count = 10;
    }
}
",
        "E0069",
        "effect handler cannot access enclosing local variable `count`",
    );

    // Narrowing an enclosing UTXO handle inside `with` is rejected.
    assert_typecheck_err(
        r"
abi E {
    effect Ping();
}
abi A {
    fn step();
}

script fn run(h: Utxo) {
    try {
        raise Ping();
    } with Ping() {
        if h is A {
            h.step();
        }
    }
}
",
        "E0069",
        "effect handler cannot access enclosing local variable `h`",
    );

    // Accessing UTXO storage inside `with` is rejected.
    assert_typecheck_err(
        r"
abi E {
    effect Ping();
}

utxo Box {
    storage {
        let mut count: i64;
    }
    main fn new() {
        yield();
    }
    pub fn touch() {
        try {
            raise Ping();
        } with Ping() {
            count = 1;
        }
    }
}
",
        "E0069",
        "effect handler cannot access enclosing storage field `count`",
    );

    // Handler with its own parameter (even with same name as outer local) and
    // calling module-level functions is still allowed.
    assert_typechecks(
        r"
abi E {
    effect Ping(count: i64) -> i64;
}

fn add_one(v: i64) -> i64 {
    v + 1
}

script fn run() {
    let count = 10;
    try {
        let _ = raise Ping(count);
    } with Ping(count) {
        add_one(count)
    }
}
",
    );
}

#[test]
fn d17_abi_narrowing_linearity_across_aliases_and_loops() {
    // Aliasing a narrowed handle via `let b = a` shares the single-call budget.
    assert_typecheck_err(
        r"
abi MyAbi {
    fn step();
}

script fn run(a: Utxo) {
    if a is MyAbi {
        let b = a;
        a.step();
        b.step();
    }
}
",
        "E0049",
        "only one method call is allowed on narrowed variable",
    );

    // Calling twice through an alias is rejected.
    assert_typecheck_err(
        r"
abi MyAbi {
    fn step();
}

script fn run(a: Utxo) {
    if a is MyAbi {
        let b = a;
        b.step();
        b.step();
    }
}
",
        "E0049",
        "only one method call is allowed on narrowed variable",
    );

    // Aliasing via tuple destructuring also shares the single-call budget.
    assert_typecheck_err(
        r"
abi MyAbi {
    fn step();
}

script fn run(a: Utxo) {
    if a is MyAbi {
        let (b, _) = (a, 1);
        a.step();
        b.step();
    }
}
",
        "E0049",
        "only one method call is allowed on narrowed variable",
    );

    // Calling a narrowed handle inside a `while` loop body when checked outside the loop is rejected.
    assert_typecheck_err(
        r"
abi MyAbi {
    fn step();
}

script fn run(a: Utxo, cond: bool) {
    if a is MyAbi {
        while (cond) {
            a.step();
        }
    }
}
",
        "E0049",
        "only one method call is allowed on narrowed variable",
    );

    // Calling a narrowed handle inside a `while` loop condition is also rejected.
    assert_typecheck_err(
        r"
abi MyAbi {
    fn check() -> bool;
}

script fn run(a: Utxo) {
    if a is MyAbi {
        while (a.check()) {
        }
    }
}
",
        "E0049",
        "only one method call is allowed on narrowed variable",
    );

    // Re-checking `if a is MyAbi` inside a loop or sequentially is allowed.
    assert_typechecks(
        r"
abi MyAbi {
    fn step();
}

script fn run(a: Utxo, cond: bool) {
    if a is MyAbi {
        a.step();
    }
    if a is MyAbi {
        a.step();
    }
    while (cond) {
        if a is MyAbi {
            a.step();
        }
    }
}
",
    );
}

#[test]
fn d18_forbid_handles_in_storage_and_across_yield() {
    // Erased Utxo handle in UTXO storage.
    assert_typecheck_err(
        r"
utxo Bad {
    storage {
        let mut peer: Utxo;
    }
    main fn new() {
        yield();
    }
}
",
        "E0070",
        "storage cannot hold a handle",
    );

    // Concrete UTXO handle nested inside Option in UTXO storage.
    assert_typecheck_err(
        r"
utxo Peer {
    main fn new() { yield(); }
}

utxo Bad {
    storage {
        let mut peer: Option<Peer>;
    }
    main fn new() {
        yield();
    }
}
",
        "E0070",
        "storage cannot hold a handle",
    );

    // Token handle in token storage.
    assert_typecheck_err(
        r"
token Bad {
    storage {
        let mut owner: Utxo;
    }
    mint fn create() {}
    impl Token {
        fn attach(u: Utxo) {}
        fn detach(u: Utxo) {}
    }
}
",
        "E0070",
        "storage cannot hold a handle",
    );

    // Handle parameter held across `yield` in `main fn`.
    assert_typecheck_err(
        r"
utxo Bad {
    main fn new(peer: Utxo) {
        yield();
    }
}
",
        "E0070",
        "cannot hold a handle across `yield`",
    );

    // Handle local held across `yield` in `main fn`.
    assert_typecheck_err(
        r"
utxo Peer {
    main fn new() { yield(); }
}

utxo Bad {
    main fn new() {
        let peer = Peer::new();
        yield();
    }
}
",
        "E0070",
        "cannot hold a handle across `yield`",
    );

    // Deferred polymorphic Option resolved to Option<Utxo> after `yield` is also caught.
    assert_typecheck_err(
        r"
utxo Bad {
    main fn new() {
        let x = Option::None;
        yield();
        let y: Option<Utxo> = x;
    }
}
",
        "E0070",
        "cannot hold a handle across `yield`",
    );

    // Temporary handle scoped inside a block that ends before `yield()` is allowed.
    assert_typechecks(
        r"
utxo Peer {
    main fn new() { yield(); }
    pub fn ping() -> i64 { 1 }
}

utxo Good {
    storage {
        let mut seen: i64;
    }
    main fn new() {
        {
            let peer = Peer::new();
            seen = disclose(peer.ping());
        }
        yield();
    }
}
",
    );
}

#[test]
fn b6_reject_method_accessed_as_field() {
    // Accessing a concrete UTXO method without calling it is rejected.
    assert_typecheck_err(
        r"
utxo Counter {
    main fn new() { yield(); }
    pub fn value() -> i64 { 42 }
}

script fn run() {
    let h = Counter::new();
    let f = h.value;
}
",
        "E0021",
        "cannot access fields on value of type",
    );

    // Accessing a narrowed ABI method without calling it is rejected.
    assert_typecheck_err(
        r"
abi A {
    fn step();
}

script fn run(x: Utxo) {
    if x is A {
        let f = x.step;
    }
}
",
        "E0021",
        "cannot access fields on value of type",
    );

    // Accessing a token method without calling it is rejected.
    assert_typecheck_err(
        r"
token Coin {
    mint fn create() {}
    burn fn destroy() {}
    impl Token {
        fn attach(u: Utxo) {}
        fn detach(u: Utxo) {}
    }
}

script fn run() {
    let c = Coin::create();
    let f = c.destroy;
}
",
        "E0021",
        "cannot access fields on value of type",
    );

    // Direct and parenthesized method calls continue to work.
    assert_typechecks(
        r"
utxo Counter {
    main fn new() { yield(); }
    pub fn value() -> i64 { 42 }
}

script fn run() -> i64 {
    let h = Counter::new();
    let a = h.value();
    let b = (h.value)();
    a + b
}
",
    );
}

#[test]
fn b14_duplicate_utxo_names_in_single_contract_vs_separate_contracts() {
    // 1. Two `utxo Counter` in the same file is rejected (E0012).
    assert_typecheck_err(
        r"
utxo Counter {
    main fn new() { yield(); }
}

utxo Counter {
    main fn new() { yield(); }
}
",
        "E0012",
        "type `Counter` is already defined",
    );

    // 2. Two `utxo Counter` in two non-`contract;` helper files belonging to the
    // same `contract;` entry is rejected (E0012).
    let mut mem = MemoryFs::new();
    mem.insert(
        "/ws/a.star",
        &b"utxo Counter { main fn new() { yield(); } }\n"[..],
    );
    mem.insert(
        "/ws/b.star",
        &b"utxo Counter { main fn new() { yield(); } }\n"[..],
    );
    mem.insert(
        "/ws/main.star",
        &b"contract;\nimport a from \"./a.star\";\nimport b from \"./b.star\";\nscript fn run() {\n    let _ = a::Counter::new();\n    let _ = b::Counter::new();\n}\n"[..],
    );
    let mut fs = FileSystem::with_vfs(mem);
    let graph = ModuleGraph::from_workspace(&mut fs, Path::new("/ws")).unwrap();
    let err = typecheck_modules(
        &graph,
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect_err("expected duplicate utxo in same contract to fail");
    assert!(
        err.errors.iter().any(|(_, e)| {
            e.code().map(|c| c.to_string()).as_deref() == Some("E0012")
                && format!("{e}").contains("type `Counter` is already defined")
        }),
        "unexpected errors: {:?}",
        err.errors
    );

    // 3. Two `utxo Counter` in TWO SEPARATE `contract;` entries imported by a
    // third `contract;` entry is accepted by the typechecker.
    let mut mem = MemoryFs::new();
    mem.insert(
        "/ws/a.star",
        &b"contract;\nutxo Counter { main fn new() { yield(); } }\n"[..],
    );
    mem.insert(
        "/ws/b.star",
        &b"contract;\nutxo Counter { main fn new() { yield(); } }\n"[..],
    );
    mem.insert(
        "/ws/main.star",
        &b"contract;\nimport a from \"./a.star\";\nimport b from \"./b.star\";\nscript fn run() {\n    let _ = a::Counter::new();\n    let _ = b::Counter::new();\n}\n"[..],
    );
    let mut fs = FileSystem::with_vfs(mem);
    let graph = ModuleGraph::from_workspace(&mut fs, Path::new("/ws")).unwrap();
    let checked = typecheck_modules(
        &graph,
        TypecheckOptions {
            capture_traces: false,
        },
    );
    assert!(
        checked.is_ok(),
        "expected separate contracts with same utxo name to typecheck, got {:?}",
        checked.err()
    );
}

#[test]
fn yield_only_in_statement_position() {
    let program = |body: &str| {
        format!(
            r"
abi Example {{
    event Value(pub x: i64);
    effect Wait(x: i64);
}}

struct Pair {{
    x: i64,
    y: i64,
}}

fn double(x: i64) -> i64 {{ x + x }}

utxo Foo {{
    main fn new(a: bool) {{ {body} }}
    pub fn add(x: i64) {{}}
}}
"
        )
    };

    for body in [
        "yield()",
        "if (a) { yield(); } else { { yield() } }",
        "while (a) { match a { true => { yield(); }, false => { yield() }, } }",
        "let true = a else { yield(); return; };",
        "try { yield(); } with Wait(x) {}",
        "if (a) { yield(); 1 } else { 2 };",
    ] {
        assert_typechecks(&program(body));
    }

    for body in [
        "let x = yield();",
        "let x = { yield(); 1 };",
        "let mut x = 1; x = if (a) { while (a) { yield(); } 1 } else { 2 };",
        "double({ yield(); 1 });",
        "Foo::new(a).add({ yield(); 1 });",
        "emit Value({ yield(); 1 });",
        "raise Wait({ yield(); 1 });",
        "Pair { x: 1, y: { yield(); 1 } };",
        "(1, { yield(); 1 });",
        "Option::Some({ yield(); 1 });",
        "1 + ({ yield(); 1 });",
        "-({ yield(); 1 });",
        "a && ({ yield(); true });",
        "if ({ yield(); a }) {}",
        "while ({ yield(); a }) {}",
        "match { yield(); a } { _ => {}, }",
        "return yield();",
        "{ let x = { yield(); 1 }; }",
    ] {
        assert_typecheck_err(&program(body), "E0074", "`yield`");
    }
}
