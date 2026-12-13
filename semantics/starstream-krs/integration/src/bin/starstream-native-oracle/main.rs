//! KINK adapter for the Starstream compiler and Wasmtime.

mod artifacts;
mod ast;
#[path = "runtime_fixture.rs"]
mod common;
mod diagnostics;
mod execution;
mod fixture;
mod replay;
mod typed;
mod wire;

use std::io::{self, BufRead, Write};

use serde_json::{Value, json};

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = std::env::args().skip(1);
    let first = args.next();
    if first.as_deref() == Some("--serve") {
        let leg = args
            .next()
            .ok_or("missing implementation name after --serve")?;
        let mode = args.next();
        return serve(&leg, mode.as_deref()).await;
    }
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    let answer = handle_request(first.as_deref(), request).await?;
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}

async fn serve(leg: &str, mode: Option<&str>) -> Result<(), Box<dyn std::error::Error>> {
    let stdin = io::stdin();
    let stdout = io::stdout();
    let mut out = io::BufWriter::new(stdout.lock());
    serde_json::to_writer(
        &mut out,
        &json!({
            "serve": "kink-adapter-serve/1",
            "leg": leg,
        }),
    )?;
    out.write_all(b"\n")?;
    out.flush()?;

    for line in stdin.lock().lines() {
        let line = line?;
        if line.trim().is_empty() {
            continue;
        }
        let row = match serde_json::from_str::<Value>(&line) {
            Ok(request) => match handle_request(mode, request).await {
                Ok(answer) => match serde_json::to_string(&answer) {
                    Ok(stdout) => json!({"row": {"status": 0, "stdout": stdout, "stderr": ""}}),
                    Err(error) => {
                        json!({"row": {"status": 1, "stdout": "", "stderr": error.to_string()}})
                    }
                },
                Err(error) => {
                    json!({"row": {"status": 1, "stdout": "", "stderr": error.to_string()}})
                }
            },
            Err(error) => {
                json!({"row": {"status": 1, "stdout": "", "stderr": error.to_string()}})
            }
        };
        serde_json::to_writer(&mut out, &row)?;
        out.write_all(b"\n")?;
        out.flush()?;
    }
    Ok(())
}

async fn handle_request(
    mode: Option<&str>,
    request: Value,
) -> Result<Value, Box<dyn std::error::Error>> {
    if mode == Some("--token-output-tail") {
        return replay::token_output_tail(request);
    }
    if mode == Some("--interleave") {
        return match replay::interleave(serde_json::from_value(request)?) {
            Ok(result) => Ok(serde_json::to_value(result)?),
            Err(starstream_interleaving_spec::interleaver::InterleavingError::InputTokenOwners) => {
                Ok(json!({"rejection": "input-token-owners"}))
            }
            Err(error) => Err(error.into()),
        };
    }
    if request["protocol"] != "kink-implementation/6" {
        return Err("unsupported KINK implementation protocol".into());
    }
    let inputs = &request["inputs"];
    if inputs["needs_sha256lib"].as_bool().unwrap_or(false)
        && !diagnostics::prebuilt_sha256lib().is_file()
    {
        return Ok(json!({
            "end": "could-not-apply",
            "reason": "the upstream fixture requires a prebuilt sha256lib.wasm",
            "readings": [],
        }));
    }
    let answer = match mode {
        Some("--parse") => ast::parse(inputs)?,
        Some("--check") => execution::check(inputs).unwrap_or_else(could_not_apply),
        Some("--typed") => typed::observe(inputs).unwrap_or_else(
            |error| json!({"end": "could-not-apply", "reason": error.to_string(), "readings": []}),
        ),
        Some("--graph-check") => diagnostics::evaluate(inputs, diagnostics::Observe::Typecheck)?,
        Some("--component-wit") => {
            diagnostics::evaluate(inputs, diagnostics::Observe::ComponentWit)?
        }
        Some("--ledger-wire") => wire::evaluate(inputs)?,
        None => execution::run(inputs).await.unwrap_or_else(could_not_apply),
        Some(mode) => return Err(format!("unknown native oracle mode {mode}").into()),
    };
    Ok(answer)
}

fn could_not_apply(error: wasmtime::Error) -> Value {
    json!({"end": "could-not-apply", "reason": format!("{error:#}"), "readings": []})
}
