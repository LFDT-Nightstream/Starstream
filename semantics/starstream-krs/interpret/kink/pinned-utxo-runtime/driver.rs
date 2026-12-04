//! Link the integration oracle's UTXO driver to the pinned compiler and runtime.
#![allow(dead_code)]

extern crate self as hex;
extern crate self as starstream_to_wasm;

use serde_json::{Value, json};
use wasmtime::ensure;

pub use pinned_codegen::{CompileOptions, CompileResult, compile};
include!("compiler-spelling.rs");

#[path = "runtime_fixture.rs"]
mod common;
mod execution;

// JSON transport for the pinned native census build, which has no hex library.
fn decode(text: &str) -> wasmtime::Result<Vec<u8>> {
    ensure!(text.len().is_multiple_of(2) && text.bytes().all(|byte| byte.is_ascii_hexdigit()));
    (0..text.len())
        .step_by(2)
        .map(|offset| u8::from_str_radix(&text[offset..offset + 2], 16).map_err(Into::into))
        .collect()
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    ensure!(std::env::args().nth(1).as_deref() == Some("--source-run"));
    let request: Value = serde_json::from_reader(std::io::stdin().lock())?;
    ensure!(request["protocol"] == "kink-implementation/6");
    let answer = execution::run(&request["inputs"]).await.unwrap_or_else(|error| {
        json!({ "end": "could-not-apply", "reason": format!("{error:#}"), "readings": [] })
    });
    serde_json::to_writer(std::io::stdout().lock(), &answer)?;
    Ok(())
}
