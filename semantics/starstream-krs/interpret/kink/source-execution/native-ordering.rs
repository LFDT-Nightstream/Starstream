//! Run the ordering fixtures on a pinned Starstream checkout.

#[allow(dead_code)]
mod common;

use std::path::PathBuf;

use common::{Ctx, ENGINE, NoopContractLookup, compile_contract};
use starstream_runtime::Contract;
use wasmtime::component::{Component, Val};
use wasmtime::{Store, error::Context as _};

#[tokio::test]
async fn scalar_ordering() -> wasmtime::Result<()> {
    let root = PathBuf::from(
        std::env::var_os("STARSTREAM_ORDERING_FIXTURES").context("ordering fixture directory")?,
    );
    for name in [
        "less",
        "less-equal",
        "greater",
        "greater-equal",
        "integer-comparisons",
        "ordering-operand-order",
        "ordering-integer-equality",
    ] {
        let source = std::fs::read_to_string(root.join(format!("{name}.star")))?;
        let wasm = compile_contract(&source).with_context(|| format!("compile {name}"))?;
        let component = Component::from_binary(&ENGINE, &wasm)?;
        let contract = Contract::new(&component, None, NoopContractLookup)?;
        let mut store = Store::new(&ENGINE, Ctx::default());
        let instance = contract.instantiate(&mut store).await?;
        let mut result = [Val::Bool(false)];
        instance
            .call_coordination_script(
                &mut store,
                &contract.get_coordination_script("example")?,
                [],
                &mut result,
            )
            .await
            .with_context(|| format!("call {name}"))?;
        assert_eq!(result, [Val::Bool(true)], "{name}");
        let events = &store.data().events;
        if name == "ordering-operand-order" {
            assert_eq!(events.len(), 8);
            for (index, event) in events.iter().enumerate() {
                assert_eq!(event.abi_name.as_ref(), "ordering");
                assert_eq!(event.name.as_ref(), "seen");
                assert_eq!(event.params.as_ref(), [Val::S32(index as i32 + 1)]);
            }
        } else {
            assert!(events.is_empty());
        }
        println!("{name}: true, {} ordered events", events.len());
    }
    Ok(())
}
