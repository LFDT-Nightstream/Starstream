//! Run the pinned overflow fixture at the native core Wasm boundary.

use anyhow::{Context, Result, anyhow, ensure};
use serde_json::{Value, json};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_to_wasm::CompileOptions;
use wasmtime::{Config, Engine, Linker, Module, Store, Trap, Val};

struct IntegerWidth {
    bits: u32,
    signed: bool,
}

impl IntegerWidth {
    fn parse(name: &str) -> Result<Self> {
        let (signed, bits) = match name {
            "i8" => (true, 8),
            "i16" => (true, 16),
            "i32" => (true, 32),
            "i64" => (true, 64),
            "u8" => (false, 8),
            "u16" => (false, 16),
            "u32" => (false, 32),
            "u64" => (false, 64),
            _ => return Err(anyhow!("unsupported checked integer width {name}")),
        };
        Ok(Self { signed, bits })
    }

    fn validate(&self, value: i128) -> Result<()> {
        let limit = 1i128 << (self.bits - u32::from(self.signed));
        let minimum = if self.signed { -limit } else { 0 };
        ensure!(
            (minimum..limit).contains(&value),
            "value {value} exceeds the requested width"
        );
        Ok(())
    }

    // Match the pinned test's sign extension and bit-preserving unsigned carriers.
    fn argument(&self, value: i128) -> Result<Val> {
        self.validate(value)?;
        Ok(if self.bits == 64 {
            Val::I64(value as i64)
        } else {
            Val::I32(value as i32)
        })
    }

    fn returned(&self, result: &Val) -> Result<Value> {
        let value = match (self.bits == 64, self.signed, result) {
            (true, true, Val::I64(value)) => i128::from(*value),
            (true, false, Val::I64(value)) => i128::from(u64::from_ne_bytes(value.to_ne_bytes())),
            (false, true, Val::I32(value)) => i128::from(*value),
            (false, false, Val::I32(value)) => i128::from(u32::from_ne_bytes(value.to_ne_bytes())),
            _ => return Err(anyhow!("Core Wasm returned the wrong integer carrier type")),
        };
        self.validate(value)?;
        if self.signed {
            Ok(json!(i64::try_from(value)?))
        } else {
            Ok(json!(u64::try_from(value)?))
        }
    }
}

pub(super) fn observe(inputs: &Value, check_overflows: bool) -> Result<Value> {
    let width_name = inputs["width"].as_str().unwrap_or("u64");
    let width = IntegerWidth::parse(width_name)?;
    let source = inputs["source"]["$hex"]
        .as_str()
        .context("expected fixture bytes")?;
    let source = String::from_utf8(hex::decode(source)?)?;
    let (program, errors) = parse_program(&source).into_output_errors();
    ensure!(
        errors.is_empty(),
        "native overflow fixture parse: {errors:?}"
    );
    let checked = typecheck_program(
        &program.context("no parsed overflow fixture")?,
        TypecheckOptions {
            capture_traces: false,
        },
    )
    .map_err(|failure| anyhow!("native overflow fixture typecheck: {:?}", failure.errors))?;
    let compiled = CompileOptions {
        check_overflows,
        ..CompileOptions::default()
    }
    .compile(&checked.program);
    ensure!(
        compiled.errors.is_empty(),
        "native overflow fixture compile: {:?}",
        compiled.errors
    );
    let wasm = compiled
        .wasm
        .context("native compiler returned no core Wasm")?;

    let name = inputs["target"]["name"]
        .as_str()
        .context("missing core Wasm export")?;
    let arguments = inputs["target"]["arguments"]
        .as_array()
        .context("missing core Wasm arguments")?;
    let arguments = arguments
        .iter()
        .map(|value| {
            let integer: i128 = value
                .as_str()
                .context("expected decimal integer argument")?
                .parse()?;
            width.argument(integer)
        })
        .collect::<Result<Vec<_>>>()?;

    let mut config = Config::new();
    config.wasm_component_model(false);
    let engine = Engine::new(&config)?;
    let module = Module::from_binary(&engine, &wasm)?;
    let mut linker = Linker::new(&engine);
    linker.define_unknown_imports_as_traps(&module)?;
    let mut store = Store::new(&engine, ());
    let instance = linker.instantiate(&mut store, &module)?;
    let function = instance
        .get_func(&mut store, name)
        .context("missing core Wasm function export")?;
    let mut result = [width.argument(0)?];
    let (outcome, guest_outcome) = match function.call(&mut store, &arguments, &mut result) {
        Ok(()) => (
            "completed",
            json!({ "Returned": {
                    "ty": width_name.to_ascii_uppercase(), "value": width.returned(&result[0])?, "resources": {}
                } }),
        ),
        Err(error)
            if matches!(
                error.downcast_ref::<Trap>(),
                Some(
                    Trap::UnreachableCodeReached
                        | Trap::IntegerOverflow
                        | Trap::IntegerDivisionByZero
                )
            ) =>
        {
            ("trap", json!({ "Trapped": { "kind": "integer-trap" } }))
        }
        Err(error) => return Err(error.into()),
    };
    Ok(json!({
        "end": "final",
        "cells": { "outcome": outcome, "reason": "", "guest_outcome": guest_outcome },
        "readings": [],
    }))
}
