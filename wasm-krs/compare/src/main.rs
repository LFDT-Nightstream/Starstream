//! `kink-implementation/6` comparator driver for `wasm-krs`.
//!
//! Subcommands:
//! - `wasm-krs-compare wasmtime` — runs Core Wasm + Component Model `.wast` scripts via Wasmtime 51.
//! - `wasm-krs-compare wabt`     — runs Core Wasm `.wast` scripts via WABT (`wast2json` + `spectest-interp`).

mod kfmt;
mod protocol;
mod wabt_runner;
mod wasmtime_runner;

use std::env;
use std::io::{self, Read};
use std::process::ExitCode;

use protocol::{Answer, PROTOCOL, Request};

fn main() -> ExitCode {
    let args: Vec<String> = env::args().skip(1).collect();
    let engine = match args.first().map(String::as_str) {
        Some("wasmtime") => "wasmtime",
        Some("wabt") => "wabt",
        other => {
            eprintln!(
                "usage: wasm-krs-compare <wasmtime|wabt> [--component-model-implements] (got {other:?})"
            );
            return ExitCode::from(2);
        }
    };
    let mut component_model_implements = false;
    for flag in args.iter().skip(1) {
        match flag.as_str() {
            "--component-model-implements" if engine == "wasmtime" => {
                component_model_implements = true;
            }
            other => {
                eprintln!("unknown flag `{other}` for engine `{engine}`");
                return ExitCode::from(2);
            }
        }
    }

    let mut raw = String::new();
    if let Err(e) = io::stdin().read_to_string(&mut raw) {
        eprintln!("failed to read kink request from stdin: {e}");
        return ExitCode::from(2);
    }

    let req: Request = match serde_json::from_str(&raw) {
        Ok(r) => r,
        Err(e) => {
            eprintln!("failed to decode kink request JSON: {e}");
            return ExitCode::from(2);
        }
    };

    if req.protocol != PROTOCOL {
        eprintln!(
            "unsupported kink protocol `{}` (expected `{PROTOCOL}`)",
            req.protocol
        );
        return ExitCode::from(2);
    }

    let Some(pgm) = req.inputs.get("PGM") else {
        eprintln!("missing required input `PGM` in kink request");
        return ExitCode::from(2);
    };

    let answer: Answer = match engine {
        "wasmtime" => wasmtime_runner::run(&pgm.text, component_model_implements),
        "wabt" => wabt_runner::run(&pgm.text),
        _ => unreachable!(),
    };

    match serde_json::to_string(&answer) {
        Ok(json) => {
            println!("{json}");
            ExitCode::SUCCESS
        }
        Err(e) => {
            eprintln!("failed to serialize kink answer JSON: {e}");
            ExitCode::from(2)
        }
    }
}
