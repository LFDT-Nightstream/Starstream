use std::{env, path::Path};

#[path = "../tests/proving/benchmark.rs"]
mod benchmark;
#[path = "../tests/common/mod.rs"]
pub mod common;
#[path = "../tests/proving/fixture.rs"]
mod fixture;

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let args: Vec<_> = env::args_os().skip(1).collect();
    match args.as_slice() {
        [mode, output] if mode == "measure" => benchmark::measure(Path::new(output)).await,
        [mode, output] if mode == "verify" => benchmark::verify(Path::new(output)).await,
        _ => anyhow::bail!("usage: benchmark-create <measure|verify> OUTPUT_DIR"),
    }
}
