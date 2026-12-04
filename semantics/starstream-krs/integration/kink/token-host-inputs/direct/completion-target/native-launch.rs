//! Standalone request entry for the completion-target token host observer.

#[allow(dead_code)]
#[path = "runtime_common.rs"]
mod common;
mod token_host_inputs;

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    anyhow::ensure!(
        std::env::args().nth(1).as_deref() == Some("--token-host-inputs"),
        "expected --token-host-inputs"
    );
    let request: serde_json::Value = serde_json::from_reader(std::io::stdin().lock())?;
    anyhow::ensure!(
        request["protocol"] == "kink-implementation/6",
        "unsupported KINK protocol"
    );
    let answer = token_host_inputs::observe(&request["inputs"])
        .await
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    serde_json::to_writer(std::io::stdout().lock(), &answer)?;
    Ok(())
}
