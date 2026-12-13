//! Live in-process native Rust oracle for the Starstream ledger KRS specifications.

mod common;
mod funding;
mod publication;
mod read;
mod rpc_interface;
mod submit;
#[cfg(test)]
mod tests;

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
    if request["protocol"] != "kink-implementation/6" {
        return Err("unsupported KINK implementation protocol".into());
    }
    let inputs = &request["inputs"];
    let answer = match mode {
        Some("--rpc-interface") => rpc_interface::evaluate(inputs).await?,
        Some("--funding") => funding::evaluate(inputs).await?,
        Some("--publication") => publication::evaluate(inputs).await?,
        Some("--read") => read::evaluate(inputs).await?,
        Some("--submit") => submit::evaluate(inputs).await?,
        Some(other) => return Err(format!("unknown ledger oracle mode `{other}`").into()),
        None => return Err("missing ledger oracle mode flag".into()),
    };
    Ok(answer)
}
