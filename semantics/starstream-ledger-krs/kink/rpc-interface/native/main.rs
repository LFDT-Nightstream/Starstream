use serde_json::json;
use wasmparser::{Validator, WasmFeatures};

#[allow(dead_code)]
#[path = "server/wit.rs"]
mod pinned_wit;

fn main() -> anyhow::Result<()> {
    let args: Vec<_> = std::env::args_os().skip(1).collect();
    let [component, output] = args.as_slice() else {
        anyhow::bail!("expected component and output paths");
    };
    let bytes = std::fs::read(component)?;
    let types = Validator::new_with_features(WasmFeatures::default() | WasmFeatures::CM_IMPLEMENTS)
        .validate_all(&bytes)?;
    let observation = match pinned_wit::utxo_wits(&bytes, &types) {
        Ok(interfaces) => {
            anyhow::ensure!(interfaces.len() == 1);
            let (instance, (text, wasm)) = interfaces.into_iter().next().unwrap();
            std::fs::write(output, &wasm)?;
            json!({
                "outcome": "derived",
                "instance": instance,
                "wit": std::str::from_utf8(&text)?,
                "encoded_length": wasm.len(),
            })
        }
        Err(error) => json!({ "outcome": "rejected", "native_error": format!("{error:#}") }),
    };
    println!("{observation}");
    Ok(())
}
