use starstream_compiler::TypecheckOptions;
use starstream_to_wasm::CompileOptions;
use wasmtime::{Config, Engine, Linker, Module, Store, Val};

fn compile_program(source: &str) -> Vec<u8> {
    compile_program_with(source, CompileOptions::default())
}

fn compile_program_wrapping(source: &str) -> Vec<u8> {
    compile_program_with(
        source,
        CompileOptions {
            check_overflows: false,
            ..CompileOptions::default()
        },
    )
}

fn compile_program_with(source: &str, options: CompileOptions) -> Vec<u8> {
    let parse_output = starstream_compiler::parse_program(source);
    let (program, errors) = parse_output.into_output_errors();
    assert!(errors.is_empty(), "Parse errors: {errors:?}");

    let program = program.expect("No program parsed");
    let success = starstream_compiler::typecheck_program(
        &program,
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect("Typecheck failed");

    let compile_result = options.compile(&success.program);
    assert!(
        compile_result.errors.is_empty(),
        "Compile errors: {:?}",
        compile_result.errors
    );

    compile_result.wasm.expect("No WASM generated")
}

fn call(wasm: &[u8], func_name: &str, params: &[Val], results: &mut [Val]) -> Result<(), String> {
    let mut config = Config::new();
    config.wasm_component_model(false);
    let engine = Engine::new(&config).unwrap();
    let module = Module::from_binary(&engine, wasm).unwrap();

    let mut linker = Linker::new(&engine);
    linker.define_unknown_imports_as_traps(&module).unwrap();
    let mut store = Store::new(&engine, ());

    let instance = linker.instantiate(&mut store, &module).unwrap();
    let func = instance
        .get_func(&mut store, func_name)
        .unwrap_or_else(|| panic!("Function {func_name} not found"));

    func.call(&mut store, params, results)
        .map_err(|e| format!("{e}"))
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

fn eval_i64_to_bool(wasm: &[u8], name: &str, params: &[i64]) -> Result<bool, String> {
    let mut results = [Val::I32(0)];
    let args: Vec<Val> = params.iter().map(|&p| Val::I64(p)).collect();
    call(wasm, name, &args, &mut results)?;
    Ok(results[0].i32().unwrap() != 0)
}

#[test]
fn test_bitwise_precedence_and_comparison() {
    let source = r"
script fn prec(a: i64, b: i64, c: i64) -> i64 {
    a | b ^ c & 15 + 1 << 2
}

script fn mask_eq(a: i64, mask: i64) -> bool {
    a & mask == 0
}
";
    let wasm = compile_program(source);
    // 15 + 1 = 16; 16 << 2 = 64; 127 & 64 = 64; 72 ^ 64 = 8; 4 | 8 = 12
    assert_eq!(eval_i64(&wasm, "prec", &[4, 72, 127]).unwrap(), 12);
    // Rust-style precedence: `(a & mask) == 0`
    assert!(eval_i64_to_bool(&wasm, "mask-eq", &[0b1010, 0b0101]).unwrap());
    assert!(!eval_i64_to_bool(&wasm, "mask-eq", &[0b1010, 0b0010]).unwrap());
}

#[test]
fn test_i64_shifts_checked_and_wrapping() {
    let source = r"
script fn shl(a: i64, b: i64) -> i64 { a << b }
script fn shr(a: i64, b: i64) -> i64 { a >> b }
";
    let checked = compile_program(source);
    assert_eq!(eval_i64(&checked, "shl", &[3, 4]).unwrap(), 48);
    assert_eq!(eval_i64(&checked, "shl", &[1, 63]).unwrap(), i64::MIN);
    assert!(eval_i64(&checked, "shl", &[1, 64]).is_err());
    assert!(eval_i64(&checked, "shl", &[1, -1]).is_err());

    assert_eq!(eval_i64(&checked, "shr", &[16, 2]).unwrap(), 4);
    assert_eq!(eval_i64(&checked, "shr", &[-8, 1]).unwrap(), -4);
    assert_eq!(eval_i64(&checked, "shr", &[i64::MIN, 63]).unwrap(), -1);
    assert!(eval_i64(&checked, "shr", &[1, 64]).is_err());
    assert!(eval_i64(&checked, "shr", &[-8, -1]).is_err());

    let wrapping = compile_program_wrapping(source);
    assert_eq!(eval_i64(&wrapping, "shl", &[1, 64]).unwrap(), 1);
    assert_eq!(eval_i64(&wrapping, "shl", &[1, -1]).unwrap(), i64::MIN);
    assert_eq!(eval_i64(&wrapping, "shr", &[16, 66]).unwrap(), 4);
    assert_eq!(eval_i64(&wrapping, "shr", &[-8, -1]).unwrap(), -1);
}

#[test]
fn test_u64_logical_right_shift_and_bounds() {
    let source = r"
script fn shl(a: u64, b: u64) -> u64 { a << b }
script fn shr(a: u64, b: u64) -> u64 { a >> b }
script fn ops(a: u64, b: u64) -> u64 { (a & b) ^ (a | b) }
";
    let checked = compile_program(source);
    assert_eq!(
        eval_i64(&checked, "shl", &[1, 63]).unwrap() as u64,
        1u64 << 63
    );
    assert_eq!(
        eval_i64(&checked, "shr", &[(1u64 << 63) as i64, 63]).unwrap() as u64,
        1u64
    );
    assert_eq!(
        eval_i64(&checked, "ops", &[0b1100, 0b1010]).unwrap(),
        0b0110
    );
    assert!(eval_i64(&checked, "shl", &[1, 64]).is_err());
    assert!(eval_i64(&checked, "shr", &[1, 64]).is_err());

    let wrapping = compile_program_wrapping(source);
    assert_eq!(eval_i64(&wrapping, "shl", &[1, 64]).unwrap(), 1);
    assert_eq!(
        eval_i64(&wrapping, "shr", &[(1u64 << 63) as i64, 127]).unwrap() as u64,
        1u64
    );
}

#[test]
fn test_sub32_and_32bit_widths_checked_and_wrapping() {
    let source = r"
script fn shl_i8(a: i8, b: i8) -> i8 { a << b }
script fn shr_i8(a: i8, b: i8) -> i8 { a >> b }
script fn shl_u8(a: u8, b: u8) -> u8 { a << b }
script fn shr_u8(a: u8, b: u8) -> u8 { a >> b }
script fn shl_i16(a: i16, b: i16) -> i16 { a << b }
script fn shr_u16(a: u16, b: u16) -> u16 { a >> b }
script fn shr_i32(a: i32, b: i32) -> i32 { a >> b }
script fn shr_u32(a: u32, b: u32) -> u32 { a >> b }
script fn bitops_i8(a: i8, b: i8) -> i8 { (a & b) | (a ^ b) }
";
    let checked = compile_program(source);
    assert_eq!(eval_i32(&checked, "shl-i8", &[1, 7]).unwrap(), -128);
    assert_eq!(eval_i32(&checked, "shr-i8", &[-128, 7]).unwrap(), -1);
    assert!(eval_i32(&checked, "shl-i8", &[1, 8]).is_err());
    assert!(eval_i32(&checked, "shl-i8", &[1, -1]).is_err());
    assert!(eval_i32(&checked, "shr-i8", &[-1, 8]).is_err());
    assert!(eval_i32(&checked, "shr-i8", &[-1, -1]).is_err());

    assert_eq!(eval_i32(&checked, "shl-u8", &[1, 7]).unwrap(), 128);
    assert_eq!(eval_i32(&checked, "shr-u8", &[255, 7]).unwrap(), 1);
    assert!(eval_i32(&checked, "shl-u8", &[1, 8]).is_err());
    assert!(eval_i32(&checked, "shr-u8", &[255, 8]).is_err());

    assert_eq!(eval_i32(&checked, "shl-i16", &[1, 15]).unwrap(), -32768);
    assert!(eval_i32(&checked, "shl-i16", &[1, 16]).is_err());
    assert_eq!(eval_i32(&checked, "shr-u16", &[0x8000, 15]).unwrap(), 1);
    assert!(eval_i32(&checked, "shr-u16", &[0x8000, 16]).is_err());

    assert_eq!(eval_i32(&checked, "shr-i32", &[i32::MIN, 31]).unwrap(), -1);
    assert_eq!(eval_i32(&checked, "shr-u32", &[i32::MIN, 31]).unwrap(), 1);
    assert!(eval_i32(&checked, "shr-i32", &[1, 32]).is_err());
    assert!(eval_i32(&checked, "shr-u32", &[1, 32]).is_err());

    assert_eq!(eval_i32(&checked, "bitops-i8", &[-1, 0x0f]).unwrap(), -1);

    let wrapping = compile_program_wrapping(source);
    // Sub-32-bit wrapping must mask mod 8 / mod 16, NOT mod 32!
    assert_eq!(eval_i32(&wrapping, "shl-i8", &[1, 8]).unwrap(), 1);
    assert_eq!(eval_i32(&wrapping, "shl-i8", &[1, -1]).unwrap(), -128);
    assert_eq!(eval_i32(&wrapping, "shr-i8", &[-128, 15]).unwrap(), -1);
    assert_eq!(eval_i32(&wrapping, "shl-u8", &[1, 9]).unwrap(), 2);
    assert_eq!(eval_i32(&wrapping, "shr-u8", &[255, 15]).unwrap(), 1);
    assert_eq!(eval_i32(&wrapping, "shl-i16", &[1, 16]).unwrap(), 1);
    assert_eq!(eval_i32(&wrapping, "shr-u16", &[0x8000, 31]).unwrap(), 1);
}

#[test]
fn test_bitwise_rejects_bool_and_mixed_widths() {
    for bad in [
        "script fn bad(a: bool, b: bool) -> bool { a & b }",
        "script fn bad(a: bool, b: bool) -> bool { a | b }",
        "script fn bad(a: bool, b: bool) -> bool { a ^ b }",
        "script fn bad(a: i32, b: i64) -> i64 { a << b }",
        "script fn bad(a: u8, b: u16) -> u8 { a >> b }",
    ] {
        let parse_output = starstream_compiler::parse_program(bad);
        let (program, errors) = parse_output.into_output_errors();
        assert!(errors.is_empty(), "Expected parse success for: {bad}");
        let res = starstream_compiler::typecheck_program(
            &program.unwrap(),
            TypecheckOptions {
                capture_traces: false,
            },
        );
        assert!(res.is_err(), "Expected typecheck error for: {bad}");
    }
}

#[test]
fn test_nested_generic_still_parses_alongside_shr() {
    let source = r"
fn f(x: Option<Option<i64>>, a: i64) -> i64 {
    a >> 1
}
";
    let parse_output = starstream_compiler::parse_program(source);
    let (program, errors) = parse_output.into_output_errors();
    assert!(errors.is_empty(), "Parse errors: {errors:?}");
    starstream_compiler::typecheck_program(
        &program.unwrap(),
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .expect("Typecheck failed");
}

#[test]
fn test_discarded_checked_shift_still_traps() {
    let source = r"
script fn discard_oob(a: i64, b: i64) -> i64 {
    a << b;
    0
}
";
    let checked = compile_program(source);
    assert!(eval_i64(&checked, "discard-oob", &[1, 64]).is_err());
}
