use anyhow::{Result, anyhow, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_interleaving_spec::Step;
use starstream_proving_runtime::{constructor_identity, method_hash_from_name};
use std::io::Read;
use wasmtime::component::Val;

#[path = "/PINNED/starstream-proving-runtime/tests/common/mod.rs"]
#[allow(unexpected_cfgs, unused_imports)]
mod proving_harness;

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut source = String::new();
    std::io::stdin().read_to_string(&mut source)?;
    ensure!(
        source == proving_harness::MULTI_UTXO,
        "expected exact pinned fixture"
    );
    let execution = proving_harness::trace_coordination_script(&source, "example").await?;
    let storage = execution
        .storage
        .iter()
        .map(|record| {
            record
                .iter()
                .map(|(name, value)| match value {
                    Val::S32(value) => {
                        Ok(json!({ "name": name, "carrier": "s32", "value": value }))
                    }
                    Val::S64(value) => {
                        Ok(json!({ "name": name, "carrier": "s64", "value": value }))
                    }
                    other => Err(anyhow!("unexpected storage field {name}: {other:?}")),
                })
                .collect::<Result<Vec<Value>>>()
        })
        .collect::<Result<Vec<_>>>()?;
    let transaction = &execution.transaction;
    let component_digest = Sha256::digest(&execution.wasm).into();
    let expected_constructor =
        constructor_identity(&execution.wasm, &component_digest, "counter-utxo", "new")?;
    let constructor_boundaries = transaction
        .execution
        .0
        .iter()
        .filter_map(|step| match step {
            Step::NewUtxo {
                constructor,
                arguments,
            } => Some(("new_utxo", constructor, arguments)),
            Step::EnterConstructor {
                constructor,
                arguments,
            } => Some(("enter_constructor", constructor, arguments)),
            _ => None,
        })
        .map(|(event, constructor, arguments)| {
            ensure!(
                *constructor == expected_constructor,
                "unexpected constructor identity in {event}"
            );
            Ok(json!({ "event": event, "constructor": constructor, "arguments": arguments }))
        })
        .collect::<Result<Vec<Value>>>()?;
    ensure!(
        constructor_boundaries.len() == 6,
        "expected three constructor boundary pairs"
    );
    println!(
        "{}",
        json!({
            "source_sha256": hex::encode(Sha256::digest(source.as_bytes())),
            "constructor": expected_constructor,
            "constructor_boundaries": constructor_boundaries,
            "method_names": {
                "increment": method_hash_from_name("increment"), "finish": method_hash_from_name("finish"),
            },
            "histories": execution.semantic_traces(),
            "execution": transaction.execution,
            "steps": transaction.trace,
            "statement": transaction.statement,
            "storage": storage,
        })
    );
    Ok(())
}
