//! Decode the selected native component from the original workspace compilation order.

use std::path::PathBuf;

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::error::Context as _;
use wasmtime::{Result, bail, ensure, format_err};

fn main() -> Result<()> {
    let mut arguments = std::env::args_os().skip(1);
    let root =
        PathBuf::from(arguments.next().context("missing workspace directory")?).canonicalize()?;
    let entry_path = root.join(arguments.next().context("missing component entry")?);
    ensure!(arguments.next().is_none(), "unexpected argument");
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &root)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let entry = graph
        .find_by_path(&entry_path)
        .context("component entry is absent")?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    for contract in typed.contract_entries() {
        // Compiling a provider records its component ID before its consumer is compiled.
        let compiled = starstream_to_wasm::compile_contract(&typed, contract);
        ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
        if contract == entry {
            let bytes = compiled
                .to_component()
                .map_err(|error| format_err!("{error:#}"))?;
            let wit_component::DecodedWasm::Component(resolve, world) =
                wit_component::decode(&bytes).map_err(|error| format_err!("{error:#}"))?
            else {
                bail!("expected a decoded component world");
            };
            println!("{}", json!({ "world": world.index(), "wit": resolve }));
            return Ok(());
        }
    }
    bail!("selected module is not a contract entry")
}
