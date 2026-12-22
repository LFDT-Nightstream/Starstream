pub mod common;

use std::sync::{Arc, LazyLock, Mutex};

use sha2::{Digest as _, Sha256};
use starstream_runtime::{Contract, Utxo, UtxoContext};
use starstream_types::encode_digest;
use tracing::{Instrument as _, info_span};
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{AsContextMut as _, Store};

use crate::common::{Ctx, ENGINE, Event, NoopContractLookup, UtxoCtx, compile_contract};

static CONTRACT: LazyLock<Contract<Ctx>> = LazyLock::new(|| {
    let wasm = compile_contract(include_str!(
        "../../starstream-to-wasm/tests/inputs/token_attach.star"
    ))
    .unwrap();
    let component = Component::from_binary(&ENGINE, &wasm).unwrap();
    let external_id = encode_digest(&Sha256::digest(&wasm).into());
    Contract::new(&component, &external_id, NoopContractLookup).expect("failed to create contract")
});

fn event(name: &str, count: u64) -> Event {
    Event {
        abi_name: "my-token-events".into(),
        name: name.into(),
        params: [Val::U64(count)].into(),
    }
}

/// Construct a `Holder` UTXO and return a handle to it usable as a script argument.
async fn new_holder(
    store: &mut Store<Ctx>,
    instance: &starstream_runtime::ContractInstance,
) -> wasmtime::Result<Val> {
    let holder = CONTRACT.get_utxo("holder")?;
    let new = CONTRACT.get_utxo_main(&holder, "[static]utxo.new")?;

    let cx = Arc::new(Mutex::new(UtxoCtx::default()));
    let utxo: Utxo<_> = instance
        .call_utxo_main(
            store.as_context_mut(),
            &holder,
            &new,
            UtxoContext::new([0; 32], 0, cx),
            [],
        )
        .await
        .context("failed to construct `Holder`")?;
    let utxo = store.data_mut().table.push(utxo)?;
    let utxo = utxo.try_into_resource_any(store.as_context_mut())?;
    Ok(Val::Resource(utxo))
}

/// A script attaching a token to a UTXO, or detaching it, runs the token's own
/// `impl Token` hooks.
#[test_log::test(tokio::test)]
async fn move_token() -> wasmtime::Result<()> {
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = CONTRACT
        .instantiate(&mut store)
        .await
        .context("failed to instantiate contract")?;

    let source = new_holder(&mut store, &instance).await?;
    let dest = new_holder(&mut store, &instance).await?;

    let move_token = CONTRACT.get_coordination_script("reuse-holder")?;
    let mut results = [Val::Bool(false)];
    instance
        .call_coordination_script(&mut store, &move_token, [source, dest], &mut results)
        .instrument(info_span!("reuse-holder"))
        .await
        .context("failed to call `reuse-holder` coordination script")?;
    let [Val::Resource(..)] = results else {
        panic!("`reuse-holder` did not return the holder");
    };

    let Ctx {
        starstream, events, ..
    } = store.into_data();
    assert_eq!(
        events,
        [
            event("attached", 1),
            event("detached", 0),
            event("attached", 1),
            event("attached", 1),
            event("attached", 1),
        ]
    );
    assert!(starstream.instance_stack.is_empty());
    assert!(starstream.effect_stack.is_empty());
    Ok(())
}

/// A script's `Token` parameter accepts a token minted outside the script.
#[test_log::test(tokio::test)]
async fn attach_minted_token() -> wasmtime::Result<()> {
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = CONTRACT
        .instantiate(&mut store)
        .await
        .context("failed to instantiate contract")?;

    let my_token = CONTRACT.get_token("my-token")?;
    let my_mint = CONTRACT.get_token_mint(&my_token, "[static]token.my-mint")?;
    let token = instance
        .call_token_mint(&mut store, &my_token, &my_mint, [])
        .instrument(info_span!("my-mint"))
        .await
        .context("failed to call `my-mint`")?;
    let token = store.data_mut().table.push(token)?;
    let token = token.try_into_resource_any(store.as_context_mut())?;

    let dest = new_holder(&mut store, &instance).await?;

    let attach_any = CONTRACT.get_coordination_script("attach-any")?;
    instance
        .call_coordination_script(&mut store, &attach_any, [Val::Resource(token), dest], [])
        .instrument(info_span!("attach-any"))
        .await
        .context("failed to call `attach-any` coordination script")?;

    let Ctx {
        starstream, events, ..
    } = store.into_data();
    assert_eq!(events, [event("attached", 1)]);
    assert!(starstream.instance_stack.is_empty());
    assert!(starstream.effect_stack.is_empty());
    Ok(())
}

/// Calls through a handle to a UTXO whose `main fn` has returned trap, and so does an attach whose
/// hook makes it return.
#[test_log::test(tokio::test)]
async fn ended_utxo_traps() -> wasmtime::Result<()> {
    let source = [
        include_str!("../../starstream-to-wasm/tests/inputs/token_attach.star"),
        "
utxo Ended {
    main fn new() {}

    pub fn get() -> i64 {
        1
    }
}

script fn get_after_end() -> i64 {
    Ended::new().get()
}

script fn attach_after_end() {
    attach_any(MyToken::my_mint(), Ended::new());
}

script fn detach_after_end() {
    let Option::None = MyToken::detach(Ended::new()) else {
        return;
    };
}

abi Ending {
    fn finish();
}

utxo Endable {
    main fn new() {
        yield(Ending);
    }

    impl Ending {
        fn finish() {
            resume;
        }
    }
}

token Finisher {
    storage {
        let mut minted: bool;
    }

    mint fn mint() {
        minted = true;
    }

    impl Token {
        fn attach(to: Utxo) {
            if to is Ending {
                to.finish();
            }
        }
        fn detach(source: Utxo) {}
    }
}

script fn attach_ending() {
    let holder: Utxo = Endable::new();
    if holder is Ending {
        Finisher::mint().attach(holder);
    }
}
",
    ]
    .concat();
    let wasm = compile_contract(&source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let external_id = encode_digest(&Sha256::digest(&wasm).into());
    let contract = Contract::new(&component, &external_id, NoopContractLookup)?;

    for name in [
        "get-after-end",
        "attach-after-end",
        "detach-after-end",
        "attach-ending",
    ] {
        let script = contract.get_coordination_script(name)?;
        let mut store = Store::new(&ENGINE, Ctx::default());
        let instance = contract.instantiate(&mut store).await?;
        let mut results = vec![Val::Bool(false); script.results().len()];
        let err = instance
            .call_coordination_script(&mut store, &script, [], &mut results)
            .await
            .expect_err(name);
        assert!(
            format!("{err:?}").contains("UTXO has ended"),
            "{name}: {err:?}"
        );
    }
    Ok(())
}
