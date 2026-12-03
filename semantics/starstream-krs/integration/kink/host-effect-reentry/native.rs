use anyhow::{Result, ensure};
use serde_json::json;
use sha2::{Digest, Sha256};
use starstream_interleaving_spec::{EntryCall, Out, StarstreamValue, Step, Trace};
use starstream_proving_runtime::effect_hash_from_names;
use std::io::{self, Read};

#[path = "/PINNED/starstream-proving-runtime/tests/common/mod.rs"]
#[allow(unexpected_cfgs, unused_imports)]
mod proving_harness;

const DIGEST: &str = "9727f7fb1c49c8f69e57a3c4e7de411a0c7bcf72a45172187aece55ef3978197";
const POPPED_DIGEST: &str = "2a26c07a653cf67db78bcaffbd49e9992f6dea1ab77bf4c739f223f1f44567ef";
const UNIT: StarstreamValue = StarstreamValue::UNIT_VALUE;

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let source_sha256 = hex::encode(Sha256::digest(source.as_bytes()));
    if source_sha256 == POPPED_DIGEST {
        let Err(error) = proving_harness::trace_coordination_script(&source, "main").await else {
            anyhow::bail!("expected original UNHANDLED_EFFECT to trap");
        };
        let message = format!("{error:?}");
        ensure!(message.contains("effect not handled"), "{message}");
        println!(
            "{}",
            json!({ "source_sha256": source_sha256, "trap": "unhandled-effect" })
        );
        return Ok(());
    }
    ensure!(
        source_sha256 == DIGEST,
        "expected exact original EFFECT_REENTRY bytes"
    );
    let execution = proving_harness::trace_coordination_script(&source, "main").await?;
    let histories = execution.semantic_traces();
    ensure!(histories.len() == 1, "expected one native instance");
    let Some(Step::EnterCall { method, arguments }) = histories[0].0.first() else {
        anyhow::bail!("expected an entry coordinator");
    };
    ensure!(*arguments == UNIT, "unexpected coordinator arguments");
    let entry = EntryCall {
        script: *method,
        arguments: arguments.clone(),
    };
    let effect = effect_hash_from_names("foo", "hello");
    let frame_id = 1;
    let body = [
        Step::PushEffectHandlerFrame { frame_id },
        Step::AddEffectHandler { effect },
        Step::RaiseEffect {
            effect,
            arguments: UNIT,
        },
        Step::EnterEffectHandler {
            frame_id,
            effect,
            arguments: UNIT,
        },
        Step::ExitEffectHandler {
            handled: true,
            result: Out(UNIT),
        },
        Step::ResumeEffect { result: Out(UNIT) },
        Step::PopEffectHandlerFrame,
        Step::Return { result: Out(UNIT) },
    ];
    ensure!(
        histories[0].0[1..] == body,
        "unexpected original instance sequence"
    );
    ensure!(
        execution.transaction.execution == Trace::with_entry(&entry, body),
        "unexpected original interleaved sequence"
    );
    println!(
        "{}",
        json!({
            "source_sha256": source_sha256,
            "effect": effect,
            "histories": histories,
            "execution": execution.transaction.execution,
        })
    );
    Ok(())
}
