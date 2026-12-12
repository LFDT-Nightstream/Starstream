//! Native ledger reference for the composed transaction handoff.

use std::io;

use serde_json::Value;

mod fixture;
mod transaction_handoff;

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    anyhow::ensure!(
        request["protocol"] == "kink-implementation/6",
        "unsupported KINK implementation protocol"
    );
    let inputs = &request["inputs"];
    let answer = match std::env::args().nth(1).as_deref() {
        None => transaction_handoff::observe(inputs).await?,
        Some("--counter-root") => {
            use wasmparser::ValType::{I32, I64};
            // Counter's first yield stores two present i64 fields (current
            // count and constructor argument), followed by the resume tag.
            let [count, initial]: [i64; 2] = serde_json::from_value(inputs.clone())?;
            let root = starstream_proving_runtime::flat_value_root(
                &[I32, I64, I32, I64, I32],
                &[1, count as u64, 1, initial as u64, 2],
            );
            serde_json::json!(root.0)
        }
        Some(other) => anyhow::bail!("unsupported native observation {other}"),
    };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}
