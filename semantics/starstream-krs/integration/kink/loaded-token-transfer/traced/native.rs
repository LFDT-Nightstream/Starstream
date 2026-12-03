#[allow(dead_code)]
mod common;
mod transfer;

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let request: serde_json::Value = serde_json::from_reader(std::io::stdin().lock())?;
    wasmtime::ensure!(request["protocol"] == "kink-implementation/6");
    let distinct = std::env::args().nth(1).as_deref() == Some("--distinct-coordinator");
    serde_json::to_writer(std::io::stdout().lock(), &transfer::evaluate(&request["inputs"], distinct).await?)?;
    Ok(())
}
