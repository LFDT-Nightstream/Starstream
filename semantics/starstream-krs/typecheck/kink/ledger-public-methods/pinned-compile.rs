use std::error::Error;
use std::io::{self, Write};
use starstream_compiler::{parse_program, typecheck_program, TypecheckOptions};

fn main() -> Result<(), Box<dyn Error>> {
    let path = std::env::args_os().nth(1).ok_or("missing contract source")?;
    let source = std::fs::read_to_string(path)?;
    let (program, errors) = parse_program(&source).into_output_errors();
    if !errors.is_empty() {
        return Err(format!("parse errors: {errors:?}").into());
    }
    let program = program.ok_or("missing parsed program")?;
    let typed = typecheck_program(&program, TypecheckOptions::default())
        .map_err(|failure| format!("type errors: {:?}", failure.errors))?;
    let compiled = starstream_to_wasm::compile(&typed.program);
    if !compiled.errors.is_empty() {
        return Err(format!("compile errors: {:?}", compiled.errors).into());
    }
    io::stdout().lock().write_all(&compiled.to_component()?)?;
    Ok(())
}
