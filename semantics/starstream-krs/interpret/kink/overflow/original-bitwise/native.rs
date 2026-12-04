//! Run the original bitwise inputs with the pinned native compiler and Core Wasmtime.

use std::io;

mod original {
    #![allow(dead_code)]
    use serde_json::{Value, json};

    include!(env!("STARSTREAM_PINNED_BITWISE_TEST"));

    pub(super) fn execute(request: Value) -> Result<Value, Box<dyn std::error::Error>> {
        let source = request["source"].as_str().ok_or("missing pinned source")?;
        let wasm = match request["checked"].as_bool() {
            Some(true) => compile_program(source),
            Some(false) => compile_program_wrapping(source),
            None => return Err("missing overflow mode".into()),
        };
        let name = request["export"].as_str().ok_or("missing export")?;
        let result_type = request["resultType"]
            .as_str()
            .ok_or("missing result type")?;
        let carrier = request["carrier"].as_str().ok_or("missing carrier")?;
        let arguments = request["arguments"].as_array().ok_or("missing arguments")?;
        let params: Vec<Val> = arguments
            .iter()
            .map(|argument| {
                let decimal = argument
                    .as_str()
                    .ok_or("expected a decimal Core argument")?;
                match carrier {
                    "i32" => Ok(Val::I32(decimal.parse()?)),
                    "i64" | "i64_to_bool" => Ok(Val::I64(decimal.parse()?)),
                    _ => Err("unsupported argument carrier".into()),
                }
            })
            .collect::<Result<_, Box<dyn std::error::Error>>>()?;
        let mut results = [match carrier {
            "i64" => Val::I64(0),
            "i32" | "i64_to_bool" => Val::I32(0),
            _ => return Err("unsupported result carrier".into()),
        }];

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
            .ok_or("missing Core Wasm export")?;
        let (outcome, guest_outcome) = match function.call(&mut store, &params, &mut results) {
            Ok(()) => {
                let (ty, value) = match (result_type, results[0]) {
                    ("bool", Val::I32(value)) => ("Bool".to_owned(), json!(value != 0)),
                    ("u64", Val::I64(value)) => ("U64".to_owned(), json!(value as u64)),
                    ("i64", Val::I64(value)) => ("I64".to_owned(), json!(value)),
                    ("u32", Val::I32(value)) => ("U32".to_owned(), json!(value as u32)),
                    ("i8" | "u8" | "i16" | "u16" | "i32", Val::I32(value)) => {
                        (result_type.to_ascii_uppercase(), json!(value))
                    }
                    _ => return Err("unexpected Core Wasm result type".into()),
                };
                (
                    "completed",
                    json!({ "Returned": { "ty": ty, "value": value, "resources": {} } }),
                )
            }
            Err(error)
                if matches!(
                    error.downcast_ref::<wasmtime::Trap>(),
                    Some(wasmtime::Trap::UnreachableCodeReached | wasmtime::Trap::IntegerOverflow)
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
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let request = serde_json::from_reader(io::stdin().lock())?;
    serde_json::to_writer(io::stdout().lock(), &original::execute(request)?)?;
    Ok(())
}
