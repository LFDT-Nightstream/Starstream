//! Standalone request launcher for the pinned host token load and burn observer.

#[allow(dead_code)]
#[path = "runtime_common.rs"]
mod common;
mod token_load_burn;

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let request: serde_json::Value = serde_json::from_reader(std::io::stdin().lock())?;
    anyhow::ensure!(
        request["protocol"] == "kink-implementation/6",
        "unsupported KINK protocol"
    );
    let answer = token_load_burn::evaluate(&request["inputs"])
        .await
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    serde_json::to_writer(std::io::stdout().lock(), &answer)?;
    Ok(())
}
