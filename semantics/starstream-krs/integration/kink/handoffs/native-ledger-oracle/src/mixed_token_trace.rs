//! Observe the statement of a mixed loaded and minted token execution.

use std::collections::BTreeSet;
use std::future::Future;
use std::pin::Pin;
use std::sync::{Arc, Mutex};

use anyhow::{Context, Result, ensure};
use serde_json::{Value, json};
use starstream_interleaving_spec::{MethodHash, QuintVerifier, ResourceHandle, Step};
use starstream_proving_runtime::{
    CapturedExecution, WasmTraceSink, decode_captured_instance, decode_captured_transaction,
    enable_tracing,
};
use starstream_runtime::{Host, StarstreamCtx, Token, Utxo, UtxoExport, bindings};
use wasmtime::component::{Resource, ResourceTable, Val, types};
use wasmtime::{Engine, Store, StoreContextMut};

use super::loaded_token_trace::{fixture_source, registered_contract};
use super::proving_harness::{Ctx, UtxoCtx};

type ResourceContext = Arc<Mutex<UtxoCtx>>;

// Keep the minted resource alive until the host calls its actual storage getter.
#[derive(Default)]
struct CaptureHost {
    table: ResourceTable,
    starstream: StarstreamCtx,
    traces: neo_wasm::WasmtimeTraceRegistry,
    minted: Vec<Token>,
    signers: BTreeSet<u64>,
}

impl bindings::starstream::std::cardano::Host for CaptureHost {
    fn block_height(&mut self) -> wasmtime::Result<i64> {
        wasmtime::bail!("unexpected Cardano host call in mixed token fixture")
    }

    fn current_slot(&mut self) -> wasmtime::Result<i64> {
        wasmtime::bail!("unexpected Cardano host call in mixed token fixture")
    }
}

impl bindings::starstream::std::ledger::Host for CaptureHost {
    fn assert_transaction_signed_by(
        &mut self,
        key: bindings::starstream::std::ledger::PublicKey,
    ) -> wasmtime::Result<()> {
        self.signers.insert(key.dummy);
        Ok(())
    }
}

impl Host for CaptureHost {
    type UtxoContext = ResourceContext;

    fn table(&mut self) -> &mut ResourceTable {
        &mut self.table
    }

    fn starstream(&mut self) -> &mut StarstreamCtx {
        &mut self.starstream
    }

    async fn call_utxo_main<'a>(
        _: StoreContextMut<'a, Self>,
        _: &Arc<str>,
        _: Option<&Arc<str>>,
        _: UtxoExport,
        _: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Self::UtxoContext,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Utxo<Self::UtxoContext>>> + Send + 'b>,
        > + Send,
    ) -> wasmtime::Result<Utxo<Self::UtxoContext>> {
        wasmtime::bail!("mixed fixture uses the loaded UTXO")
    }

    fn has_method(
        store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<bool> {
        Ok(store
            .data()
            .table
            .get(&utxo)?
            .context()
            .lock()
            .unwrap()
            .methods
            .contains(&hash))
    }

    fn drop_utxo(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(utxo)?;
        Ok(())
    }

    fn implements_method(
        mut store: StoreContextMut<Self>,
        cx: Resource<Self::UtxoContext>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<()> {
        store
            .data_mut()
            .table
            .get(&cx)?
            .lock()
            .unwrap()
            .methods
            .push(hash);
        Ok(())
    }

    fn resume(
        mut store: StoreContextMut<Self>,
        cx: Resource<Self::UtxoContext>,
    ) -> wasmtime::Result<()> {
        store
            .data_mut()
            .table
            .get(&cx)?
            .lock()
            .unwrap()
            .methods
            .clear();
        Ok(())
    }

    fn drop_utxo_context(
        mut store: StoreContextMut<Self>,
        cx: Resource<Self::UtxoContext>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(cx)?;
        Ok(())
    }

    async fn mint_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        _: &Arc<str>,
        _: Option<&Arc<str>>,
        mint: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<Token>> + Send + 'b>>
        + Send,
    ) -> wasmtime::Result<Token> {
        let token = mint(&mut store).await?;
        store.data_mut().minted.push(token.clone());
        Ok(token)
    }

    fn drop_token(
        mut store: StoreContextMut<Self>,
        token: Resource<Token>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(token)?;
        Ok(())
    }

    fn emit_event(
        _: StoreContextMut<Self>,
        _: &Arc<str>,
        _: &Arc<str>,
        _: types::ComponentFunc,
        _: &[Val],
    ) -> wasmtime::Result<()> {
        Ok(())
    }
}

impl WasmTraceSink for CaptureHost {
    fn wasm_trace_registry(&self) -> &neo_wasm::WasmtimeTraceRegistry {
        &self.traces
    }

    fn wasm_trace_registry_mut(&mut self) -> &mut neo_wasm::WasmtimeTraceRegistry {
        &mut self.traces
    }
}

struct Setup {
    utxo_fields: Vec<(String, Val)>,
    token_fields: Vec<(String, Val)>,
    methods: Vec<(u64, u64, u64, u64)>,
}

async fn setup(engine: &Engine, payment_source: &str, token_source: &str) -> Result<Setup> {
    let mut store = Store::new(engine, Ctx::default());
    let payment = registered_contract(payment_source, &mut store)?;
    let tokens = registered_contract(token_source, &mut store)?;
    let coordinator = payment.instantiate(&mut store).await?;
    let token_instance = tokens.instantiate(&mut store).await?;
    let export = tokens.get_token("my-token")?;
    let token = token_instance
        .load_token(
            &mut store,
            &export,
            export.storage(),
            [("attached".to_owned(), Val::S64(0))],
        )
        .await?;
    let handle = store.data_mut().table().push(token.clone())?;
    let handle = handle.try_into_resource_any(&mut store)?;
    coordinator
        .call_coordination_script(
            &mut store,
            &payment.get_coordination_script("send-single-token")?,
            [
                Val::Record(vec![("dummy".to_owned(), Val::U64(17))]),
                Val::Resource(handle),
            ],
            [],
        )
        .await?;
    let [utxo] = store.data().created.as_slice() else {
        anyhow::bail!("setup must produce exactly one payment output");
    };
    let utxo = utxo.clone();
    let methods = utxo.context().lock().unwrap().methods.clone();
    let export_utxo = payment.get_utxo("pay-to-public-key")?;
    let utxo_fields = utxo
        .storage(export_utxo.storage().context("payment storage")?)
        .call_get(&mut store)
        .await?;
    let token_fields = token.storage(export.storage()).call_get(&mut store).await?;
    ensure!(
        matches!(token_fields.as_slice(), [(name, Val::S64(1))] if name == "attached"),
        "the prior token's actual attachment did not update its storage"
    );
    Ok(Setup {
        utxo_fields,
        token_fields,
        methods,
    })
}

pub(super) async fn capture(inputs: &Value) -> Result<CapturedExecution> {
    capture_loaded(inputs, "mint-after-input", Some("payment-token")).await
}

pub(super) async fn capture_loaded(
    inputs: &Value,
    script: &str,
    mint_export: Option<&str>,
) -> Result<CapturedExecution> {
    let payment_source = fixture_source(&inputs["payment_source"])?;
    let token_source = fixture_source(&inputs["token_source"])?;
    let mint_source = if mint_export.is_some() {
        fixture_source(&inputs["mint_source"])?
    } else {
        String::new()
    };
    let extension = fixture_source(&inputs["extension"])?;
    let scenario = format!("{payment_source}\n{mint_source}\n{extension}");
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let saved = setup(&engine, &payment_source, &token_source).await?;
    let mut store = Store::new(&engine, CaptureHost::default());
    let payment = registered_contract(&scenario, &mut store)?;
    let token_contract = registered_contract(&token_source, &mut store)?;
    enable_tracing(&mut store)?;
    let coordinator = payment.instantiate(&mut store).await?;
    let utxo_instance = payment.instantiate(&mut store).await?;
    let initial_token_instance = token_contract.instantiate(&mut store).await?;
    let utxo_export = payment.get_utxo("pay-to-public-key")?;
    let utxo_storage = utxo_export.storage().context("payment storage")?;
    let context = Arc::new(Mutex::new(UtxoCtx {
        methods: saved.methods.clone(),
    }));
    let context_handle = store.data_mut().table().push(context.clone())?;
    let context_handle = context_handle.try_into_resource_any(&mut store)?;
    let utxo = utxo_instance
        .load_utxo(
            &mut store,
            &utxo_export,
            utxo_storage,
            context,
            [
                Val::Resource(context_handle),
                Val::Record(saved.utxo_fields),
            ],
        )
        .await?;
    let token_export = token_contract.get_token("my-token")?;
    let prior = initial_token_instance
        .load_token(
            &mut store,
            &token_export,
            token_export.storage(),
            saved.token_fields,
        )
        .await?;
    let utxo_handle = store.data_mut().table().push(utxo.clone())?;
    let utxo_handle = utxo_handle.try_into_resource_any(&mut store)?;
    let token_handle = store.data_mut().table().push(prior.clone())?;
    let token_handle = token_handle.try_into_resource_any(&mut store)?;
    coordinator
        .call_coordination_script(
            &mut store,
            &payment.get_coordination_script(script)?,
            [Val::Resource(utxo_handle), Val::Resource(token_handle)],
            [],
        )
        .await?;
    let minted = store.data().minted.clone();
    ensure!(
        minted.len() == usize::from(mint_export.is_some()),
        "{script} produced an unexpected number of minted tokens"
    );
    utxo.storage(utxo_storage).call_get(&mut store).await?;
    prior
        .storage(token_export.storage())
        .call_get(&mut store)
        .await?;
    if let (Some(minted), Some(export)) = (minted.first(), mint_export) {
        let export = payment.get_token(export)?;
        minted
            .storage(export.storage())
            .call_get(&mut store)
            .await?;
    }

    let registry = store.data().wasm_trace_registry();
    let (_, root) = registry
        .instances()?
        .next()
        .context("missing entry coordinator")?;
    let root = decode_captured_instance(root, &mut std::iter::empty())
        .map_err(|error| error.context("decode the entry coordinator"))?;
    let Some(Step::EnterCall { arguments, .. }) = root.0.first() else {
        anyhow::bail!("missing mixed-token entry");
    };
    let [utxo_alias, token_alias, 0, 0] = arguments.0 else {
        anyhow::bail!("unexpected mixed-token entry arguments {arguments:?}");
    };
    let aliases = [
        ResourceHandle(u32::try_from(utxo_alias)?),
        ResourceHandle(u32::try_from(token_alias)?),
    ];
    let methods = saved
        .methods
        .into_iter()
        .map(|(a, b, c, d)| MethodHash::from_u64_words([a, b, c, d]))
        .collect();
    // The setup invocation attached the prior token to this one restored UTXO.
    let captured = decode_captured_transaction(registry, aliases, &[methods], &[0])?;
    ensure!(
        captured.transaction.statement.signers == store.data().signers,
        "captured signer set differs from accepted ledger host calls"
    );
    Ok(captured)
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let captured = capture(inputs).await?;
    let transaction = &captured.transaction;
    QuintVerifier::new()?.verify_transaction(&transaction.trace, &transaction.statement)?;
    let inputs = transaction
        .statement
        .input_tokens
        .iter()
        .map(|input| json!({ "Input": input }))
        .collect::<Vec<_>>();
    let outputs = transaction
        .statement
        .output_tokens
        .iter()
        .map(|output| {
            json!({
                "Output": { "id": output.token, "owner": output.owner, "storage": output.storage },
            })
        })
        .collect::<Vec<_>>();
    Ok(json!({
        "end": "final",
        "cells": {
            "input_tokens": inputs,
            "output_tokens": outputs,
            "token_processes": transaction.tokens.iter().map(|index| index.0).collect::<Vec<_>>(),
            "replayed": true,
        },
        "readings": [],
    }))
}
