//! End-to-end Wasm execution tests for codegen defects uncovered by the
//! Starstream KRS differential parity suites.

use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_to_wasm::CompileOptions;
use wasmtime::{Config, Engine, Linker, Module, Store, Val};

fn compile_program(source: &str) -> Vec<u8> {
    let parse_output = parse_program(source);
    assert!(
        parse_output.errors().is_empty(),
        "Parse errors: {:?}",
        parse_output.errors()
    );
    let program = parse_output.program().expect("Failed to parse program");

    let typecheck_result = typecheck_program(
        program,
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect("Typecheck failed");

    let compile_result = CompileOptions::default().compile(&typecheck_result.program);
    assert!(
        compile_result.errors.is_empty(),
        "Compile errors: {:?}",
        compile_result.errors
    );
    compile_result.wasm.expect("No wasm output")
}

fn call(wasm: &[u8], name: &str, args: &[Val], results: &mut [Val]) -> Result<(), String> {
    let mut config = Config::new();
    config.wasm_component_model(false);
    let engine = Engine::new(&config).unwrap();
    let module = Module::from_binary(&engine, wasm).unwrap();
    let mut linker = Linker::new(&engine);
    linker.define_unknown_imports_as_traps(&module).unwrap();
    let mut store = Store::new(&engine, ());
    let instance = linker.instantiate(&mut store, &module).unwrap();
    let func = instance
        .get_func(&mut store, name)
        .unwrap_or_else(|| panic!("function `{name}` not exported"));
    func.call(&mut store, args, results)
        .map_err(|err| err.to_string())
}

fn eval_i64(wasm: &[u8], name: &str, params: &[i64]) -> Result<i64, String> {
    let mut results = [Val::I64(0)];
    let args: Vec<Val> = params.iter().map(|&p| Val::I64(p)).collect();
    call(wasm, name, &args, &mut results)?;
    Ok(results[0].i64().unwrap())
}

fn eval_i32(wasm: &[u8], name: &str, params: &[i32]) -> Result<i32, String> {
    let mut results = [Val::I32(0)];
    let args: Vec<Val> = params.iter().map(|&p| Val::I32(p)).collect();
    call(wasm, name, &args, &mut results)?;
    Ok(results[0].i32().unwrap())
}

#[test]
fn test_return_before_unreachable_tail_does_not_panic_or_trap() {
    let source = r"
script fn skip_remainder(x: i64) -> i64 {
    return x + 1;
    x / 0
}

script fn match_early_return(x: i64) -> i64 {
    match x {
        0 => {
            return 99;
            x / 0
        },
        other => { other + 1 },
    }
}
";
    let wasm = compile_program(source);
    assert_eq!(eval_i64(&wasm, "skip-remainder", &[41]).unwrap(), 42);
    assert_eq!(eval_i64(&wasm, "match-early-return", &[0]).unwrap(), 99);
    assert_eq!(eval_i64(&wasm, "match-early-return", &[5]).unwrap(), 6);
}

#[test]
fn test_scalar_and_nested_wildcard_pattern_bindings() {
    let source = r"
script fn match_integer(x: u8) -> u8 {
    match x + 1 {
        1 => { 10 },
        0xFF => { 20 },
        remaining => { remaining },
    }
}

script fn match_tuple_wildcard(a: i64, b: i64) -> i64 {
    match (a, b) {
        (1, 2) => { 100 },
        (whole, 3) => { whole * 10 },
        (_, other) => { other },
    }
}
";
    let wasm = compile_program(source);
    assert_eq!(eval_i32(&wasm, "match-integer", &[0]).unwrap(), 10);
    assert_eq!(eval_i32(&wasm, "match-integer", &[254]).unwrap(), 20);
    assert_eq!(eval_i32(&wasm, "match-integer", &[41]).unwrap(), 42);

    assert_eq!(
        eval_i64(&wasm, "match-tuple-wildcard", &[1, 2]).unwrap(),
        100
    );
    assert_eq!(
        eval_i64(&wasm, "match-tuple-wildcard", &[7, 3]).unwrap(),
        70
    );
    assert_eq!(eval_i64(&wasm, "match-tuple-wildcard", &[7, 9]).unwrap(), 9);
}

#[test]
fn test_forward_and_recursive_function_calls() {
    let source = r"
script fn forward_caller(x: i64) -> i64 {
    declared_later(x) + 1
}

fn declared_later(x: i64) -> i64 {
    x * 2
}

script fn fact(n: i64) -> i64 {
    if (n <= 1) {
        1
    } else {
        n * fact(n - 1)
    }
}

script fn is_even(n: i64) -> i64 {
    if (n == 0) {
        1
    } else {
        is_odd(n - 1)
    }
}

fn is_odd(n: i64) -> i64 {
    if (n == 0) {
        0
    } else {
        is_even(n - 1)
    }
}
";
    let wasm = compile_program(source);
    assert_eq!(eval_i64(&wasm, "forward-caller", &[20]).unwrap(), 41);
    assert_eq!(eval_i64(&wasm, "fact", &[5]).unwrap(), 120);
    assert_eq!(eval_i64(&wasm, "is-even", &[6]).unwrap(), 1);
    assert_eq!(eval_i64(&wasm, "is-even", &[7]).unwrap(), 0);
}

#[path = "../../starstream-runtime/tests/common/mod.rs"]
pub mod common;

#[test]
fn test_b12_effect_handler_renamed_and_wildcard_binders() {
    use starstream_runtime::Contract;
    use wasmtime::component::{Component, Val as ComponentVal};

    let source = r"
abi Effects {
    effect Ask(input: i64, ignored: i64) -> i64;
}

script fn run() -> i64 {
    let mut out = 0;
    try {
        out = raise Ask(32, 999);
    } with Ask(value, _) {
        value + 10
    }
    out
}
";
    let component_wasm = common::compile_contract(source).expect("compile component");
    let component = Component::new(&common::ENGINE, &component_wasm).expect("load component");
    let contract = Contract::<common::Ctx>::new(&component, "test-b12", common::NoopContractLookup)
        .expect("contract");
    let script = contract
        .get_coordination_script("run")
        .expect("coordination script `run`");

    let rt = tokio::runtime::Runtime::new().unwrap();
    let result = rt.block_on(async {
        let mut store = Store::new(&common::ENGINE, common::Ctx::default());
        let instance = contract.instantiate(&mut store).await.expect("instantiate");
        let mut results = [ComponentVal::S64(0)];
        instance
            .call_coordination_script(&mut store, &script, &[], &mut results)
            .await
            .expect("call `run`");
        results[0].clone()
    });
    assert_eq!(result, ComponentVal::S64(42));
}

fn assert_wit_collision_error(source: &str, expected_wit_name: &str) {
    let parsed = parse_program(source);
    assert!(
        parsed.errors().is_empty(),
        "parse failed: {:?}",
        parsed.errors()
    );
    let checked = typecheck_program(parsed.program().unwrap(), TypecheckOptions::default())
        .expect("expected program to typecheck before codegen collision check");
    let compiled = starstream_to_wasm::compile(&checked.program);
    assert!(
        compiled.wasm.is_none(),
        "expected codegen to reject WIT collision `{expected_wit_name}`, but it succeeded:\n{source}"
    );
    assert!(
        !compiled.errors.is_empty(),
        "expected non-empty compile errors for WIT collision `{expected_wit_name}`"
    );
    let err = &compiled.errors[0];
    assert!(
        err.message.contains(expected_wit_name)
            && (err.message.contains("collision") || err.message.contains("duplicate WIT")),
        "expected user-friendly collision diagnostic mentioning `{expected_wit_name}`, got: {}",
        err.message
    );
    assert!(
        err.secondary.is_some(),
        "expected dual-span secondary label pointing to first declaration, got: {err:?}"
    );
    assert!(
        err.help.is_some(),
        "expected help message explaining kebab-case normalization, got: {err:?}"
    );
}

#[test]
fn test_d21_wit_kebab_case_collisions_produce_source_errors() {
    // Script export collision: `fooBar` and `foo_bar` -> `foo-bar`.
    assert_wit_collision_error(
        r"
script fn fooBar() {}
script fn foo_bar() {}
",
        "foo-bar",
    );

    // Struct field collision.
    assert_wit_collision_error(
        r"
struct Pair {
    fooBar: i64,
    foo_bar: i64,
}
",
        "foo-bar",
    );

    // Enum variant collision.
    assert_wit_collision_error(
        r"
enum Choice {
    FooBar,
    Foo_Bar,
}
",
        "foo-bar",
    );

    // Canonical Component Model collision ignoring hyphens: `foo_bar` (`foo-bar`) vs `foobar`.
    assert_wit_collision_error(
        r"
script fn foo_bar() {}
script fn foobar() {}
",
        "foobar",
    );

    // Parameter collision on exported script.
    assert_wit_collision_error(
        r"
script fn take(fooBar: i64, foo_bar: i64) -> i64 {
    fooBar + foo_bar
}
",
        "foo-bar",
    );

    // ABI member collision across ABIs with the same canonical WIT interface name.
    assert_wit_collision_error(
        r"
abi FooBar {
    fn ping();
}
abi Foo_Bar {
    fn ping();
}
",
        "ping",
    );

    // ABI interface collision when distinct kebab names share a canonical key in the same package.
    assert_wit_collision_error(
        r"
abi FooBar {
    fn ping();
}
abi Foobar {
    fn pong();
}
",
        "foobar",
    );

    // UTXO storage field collision.
    assert_wit_collision_error(
        r"
utxo Box {
    storage {
        let mut totalCount: i64;
        let mut total_count: i64;
    }
    main fn new() {
        yield();
    }
}
",
        "total-count",
    );

    // UTXO ABI-prefixed method collision (`Foo::bar_baz` vs `FooBar::baz` -> `foo-bar-baz`).
    assert_wit_collision_error(
        r"
abi Foo {
    fn bar_baz();
}
abi FooBar {
    fn baz();
}
utxo Clash {
    main fn new() {
        yield(Foo, FooBar);
    }
    impl Foo {
        fn bar_baz() {}
    }
    impl FooBar {
        fn baz() {}
    }
}
",
        "foo-bar-baz",
    );

    // Canonical UTXO ABI-prefixed method collision ignoring hyphens (`A::bvalue` vs `Ab::value`).
    assert_wit_collision_error(
        r"
abi A {
    fn bvalue();
}
abi Ab {
    fn value();
}
utxo Clash {
    main fn new() {
        yield(A, Ab);
    }
    impl A {
        fn bvalue() {}
    }
    impl Ab {
        fn value() {}
    }
}
",
        "ab-value",
    );

    // UTXO static constructor vs instance method collision (`[static]utxo.a-value` vs `[method]utxo.a-value`).
    assert_wit_collision_error(
        r"
abi A {
    fn value();
}
utxo Clash {
    main fn a_value() {
        yield(A);
    }
    impl A {
        fn value() {}
    }
}
",
        "a-value",
    );

    // Token `mint fn` vs `burn fn` collision.
    assert_wit_collision_error(
        r"
token Coin {
    storage {
        let mut amount: u64;
    }
    mint fn destroy() {
        amount = 1;
    }
    burn fn destroy() {}
    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
",
        "destroy",
    );

    // Reserved parameter name on token `burn fn` (`this`) and `effect` (`frame-id`).
    for (source, reserved) in [
        (
            r"
token Coin {
    storage { let mut amount: u64; }
    mint fn new() { amount = 1; }
    burn fn end(this: u64) {}
    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
",
            "this",
        ),
        (
            r"
abi E {
    effect Ping(frame_id: i64);
}
",
            "frame-id",
        ),
    ] {
        let parsed = parse_program(source);
        assert!(parsed.errors().is_empty(), "{:?}", parsed.errors());
        let checked = typecheck_program(parsed.program().unwrap(), TypecheckOptions::default())
            .expect("expected program to typecheck");
        let compiled = starstream_to_wasm::compile(&checked.program);
        assert!(
            compiled.wasm.is_none()
                && compiled
                    .errors
                    .iter()
                    .any(|e| e.message.contains(reserved) && e.message.contains("reserved")),
            "expected reserved-parameter error mentioning `{reserved}`, got: {:?}",
            compiled.errors
        );
    }

    // Valid cases that MUST NOT falsely collide:
    // 1. Struct and script function sharing a kebab-case name.
    let _ = common::compile_contract(
        r"
struct Transfer { x: i64 }
script fn transfer(t: Transfer) -> i64 { t.x }
",
    )
    .expect("struct + script fn with same kebab-case name should compile");

    // 2. Separate ABIs with the same kebab-case name (`foo-bar`) and non-overlapping members.
    let _ = common::compile_contract(
        r"
abi FooBar { fn ping(); }
abi Foo_Bar { fn pong(); }
script fn run(u: Utxo) {
    if u is FooBar { u.ping(); }
    if u is Foo_Bar { u.pong(); }
}
",
    )
    .expect("non-overlapping ABIs with same kebab-case name should compile");

    // 3. Cross-module collision includes the other module's path in `help`.
    {
        use starstream_compiler::{ModuleGraph, typecheck_modules};
        use starstream_types::{FileSystem, MemoryFs};
        use std::path::Path;

        let mut mem = MemoryFs::new();
        mem.insert("/ws/helper.star", &b"script fn fooBar() {}\n"[..]);
        mem.insert(
            "/ws/main.star",
            &b"contract;\nimport { fooBar } from \"./helper.star\";\nscript fn foo_bar() {}\n"[..],
        );
        let mut fs = FileSystem::with_vfs(mem);
        let (graph, entry) = ModuleGraph::from_entry(&mut fs, Path::new("/ws/main.star")).unwrap();
        let checked = typecheck_modules(&graph, TypecheckOptions::default()).unwrap();
        let compiled = starstream_to_wasm::compile_contract(&checked, entry);
        assert!(compiled.wasm.is_none());
        let err = &compiled.errors[0];
        assert!(
            err.help
                .as_deref()
                .is_some_and(|h| h.contains("helper.star")),
            "expected cross-module collision help to mention `helper.star`, got: {err:?}"
        );
    }
}

#[test]
fn test_d21_overlapping_abi_methods_and_abi_qualified_identity() {
    use starstream_runtime::Contract;
    use wasmtime::component::{Component, Val as ComponentVal};

    let source = r"
abi A {
    fn value() -> i64;
}

abi B {
    fn value(delta: i64) -> i64;
}

abi SameSig {
    fn value() -> i64;
}

utxo Dual {
    main fn new() {
        yield(A, B);
    }

    impl A {
        fn value() -> i64 {
            10
        }
    }

    impl B {
        fn value(delta: i64) -> i64 {
            20 + delta
        }
    }
}

utxo OnlyA {
    main fn new() {
        yield(A);
    }

    impl A {
        fn value() -> i64 {
            7
        }
    }
}

script fn dispatch_both() -> i64 {
    let u: Utxo = Dual::new();
    let from_a = if u is A { u.value() } else { 0 };
    let from_b = if u is B { u.value(5) } else { 0 };
    from_a * 100 + from_b
}

script fn abi_identity_isolated() -> i64 {
    let u: Utxo = OnlyA::new();
    let matches_a = if u is A { u.value() } else { 0 };
    // `SameSig` has the exact same method name and signature as `A`,
    // so `u is SameSig` MUST be false because method identity includes the ABI name.
    let matches_same_sig = if u is SameSig { u.value() } else { 0 };
    matches_a * 100 + matches_same_sig
}
";
    let component_wasm = common::compile_contract(source).expect("compile component");
    let component = Component::new(&common::ENGINE, &component_wasm).expect("load component");
    let contract = Contract::<common::Ctx>::new(&component, "test-d21", common::NoopContractLookup)
        .expect("contract");
    let dispatch_both = contract
        .get_coordination_script("dispatch-both")
        .expect("script `dispatch-both`");
    let abi_identity_isolated = contract
        .get_coordination_script("abi-identity-isolated")
        .expect("script `abi-identity-isolated`");

    let rt = tokio::runtime::Runtime::new().unwrap();
    let (both_res, isolated_res) = rt.block_on(async {
        let mut store = Store::new(&common::ENGINE, common::Ctx::default());
        let instance = contract.instantiate(&mut store).await.expect("instantiate");
        let mut res1 = [ComponentVal::S64(0)];
        instance
            .call_coordination_script(&mut store, &dispatch_both, &[], &mut res1)
            .await
            .expect("call `dispatch-both`");

        let mut store2 = Store::new(&common::ENGINE, common::Ctx::default());
        let instance2 = contract
            .instantiate(&mut store2)
            .await
            .expect("instantiate");
        let mut res2 = [ComponentVal::S64(0)];
        instance2
            .call_coordination_script(&mut store2, &abi_identity_isolated, &[], &mut res2)
            .await
            .expect("call `abi-identity-isolated`");
        (res1[0].clone(), res2[0].clone())
    });

    // Dual: A::value() == 10, B::value(5) == 25 -> 1025
    assert_eq!(both_res, ComponentVal::S64(1025));
    // OnlyA: A::value() == 7, SameSig::value() NOT matched (0) -> 700
    assert_eq!(isolated_res, ComponentVal::S64(700));
}
