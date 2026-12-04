use std::io;

use anyhow::{Context, Result};
use serde_json::{Value, json};
use starstream_interleaving_spec::interleaver::{
    interleave_execution_only, interleave_transaction,
};
use starstream_interleaving_spec::{QuintVerifier, Trace};

#[path = "archive/starstream-proving-runtime/tests/common/mod.rs"]
#[allow(unused_imports, unexpected_cfgs)]
mod common;

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    let mut args = std::env::args().skip(1);
    let peer = args.next().context("missing replay peer")?;
    let boundary = args.next();
    let full_transaction = match boundary.as_deref() {
        None | Some("execution-only") => false,
        Some("transaction") => true,
        _ => anyhow::bail!("expected execution-only or transaction"),
    };
    let quint = request["quint"].as_str().context("missing Quint command")?;
    let verifier = QuintVerifier::with_command(quint)?;
    let observation = match (peer.as_str(), full_transaction) {
        ("native-capture", true) => {
            let source = request["source"].as_str().context("missing exact source")?;
            let captured = common::trace_coordination_script(source, "mint-payment").await?;
            let transaction = captured.transaction;
            verifier.verify_transaction(&transaction.trace, &transaction.statement)?;
            let [payment] = captured.storage.as_slice() else {
                anyhow::bail!("expected one finalized payment output")
            };
            let recipient = payment.iter().find(|(field, _)| field == "recipient");
            let Some((_, wasmtime::component::Val::S64(recipient))) = recipient else {
                anyhow::bail!("expected the public recipient in the native getter")
            };
            json!({
                "trace": transaction.trace,
                "statement": transaction.statement,
                "recipient": recipient,
            })
        }
        ("guest-projection", true) => {
            let traces: Vec<Trace> = serde_json::from_value(request["instances"].clone())?;
            let transaction = interleave_transaction(&traces)?;
            verifier.verify_transaction(&transaction.trace, &transaction.statement)?;
            json!({ "trace": transaction.trace, "statement": transaction.statement })
        }
        ("native-capture", false) => {
            let source = request["source"].as_str().context("missing exact source")?;
            let execution = common::trace_coordination_script(source, "mint-payment")
                .await?
                .transaction
                .execution;
            verifier.verify(&execution)?;
            json!(execution)
        }
        ("guest-projection", false) => {
            let traces: Vec<Trace> = serde_json::from_value(request["instances"].clone())?;
            let execution = interleave_execution_only(&traces)?;
            verifier.verify(&execution)?;
            json!(execution)
        }
        _ => anyhow::bail!("expected native-capture or guest-projection"),
    };
    serde_json::to_writer(io::stdout().lock(), &observation)?;
    Ok(())
}
