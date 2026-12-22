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

#[test]
fn branching_operands() {
    let wasm = compile_program(
        r"
struct Pair {
    x: i64,
    y: i64,
}

enum Payload {
    Fields { x: i64, y: i64 },
}

fn digits(x: i64, y: i64, z: i64) -> i64 {
    100 * x + 10 * y + z
}

fn pick(x: i64, p: bool, q: bool) -> i64 {
    if (p && q) { x } else { 0 }
}

script fn binary(x: i64) -> i64 {
    1 + (if (x == 0) { 2 } else { 3 })
}

script fn negation(x: i64) -> i64 {
    -(match x { 0 => { 2 }, _ => { 3 }, })
}

script fn arguments(x: i64) -> i64 {
    let mut n = 1;
    digits(n, ({ n = 2; if (x == 0) { 5 } else { 6 } }), n)
}

script fn logical(x: i64) -> i64 {
    pick(7, x == 0 || x == 1, x == 1 && true)
}

script fn constructors(x: i64) -> i64 {
    let Pair { x: a, y: b } = Pair { x: 1, y: if (x == 0) { 2 } else { 3 } };
    let Payload::Fields { x: c, y: d } = Payload::Fields {
        x: 4,
        y: if (x == 0) { 5 } else { 6 },
    };
    let (e, Option::Some(f)) = (7, Option::Some(if (x == 0) { 8 } else { 9 })) else {
        return 0;
    };
    1000 * digits(a, b, c) + digits(d, e, f)
}
",
    );
    for (name, x, expected) in [
        ("binary", 0, 3),
        ("binary", 1, 4),
        ("negation", 0, -2),
        ("negation", 1, -3),
        ("arguments", 0, 152),
        ("arguments", 1, 162),
        ("logical", 0, 0),
        ("logical", 1, 7),
        ("constructors", 0, 124_578),
        ("constructors", 1, 134_679),
    ] {
        assert_eq!(eval_i64(&wasm, name, &[x]), Ok(expected), "{name}({x})");
    }
}
