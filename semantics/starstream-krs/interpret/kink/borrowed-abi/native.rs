//! Run the consumer with a borrowed UTXO from a separate native component.

use std::sync::{Arc, Mutex};

use super::common::{Ctx, ENGINE, NoopContractLookup, UtxoCtx, compile_contract};
use starstream_runtime::Contract;
use wasmtime::component::{Component, Val, types::Type};
use wasmtime::{Store, bail, ensure};

pub(super) async fn value(consumer_source: &str, provider_source: &str) -> wasmtime::Result<i32> {
    let consumer = Component::from_binary(&ENGINE, &compile_contract(consumer_source)?)?;
    let consumer = Contract::<Ctx>::new(&consumer, None, NoopContractLookup)?;
    let script = consumer.get_coordination_script("maybe-hello")?;
    let argument_types: Vec<_> = script.ty().params().collect();
    ensure!(
        matches!(argument_types.as_slice(), [(_, Type::Borrow(_))]),
        "the consumer must borrow one resource",
    );

    let provider = Component::from_binary(&ENGINE, &compile_contract(provider_source)?)?;
    let provider = Contract::<Ctx>::new(&provider, None, NoopContractLookup)?;
    let export = provider.get_utxo("provider")?;
    let constructor = provider.get_utxo_main(&export, "[static]utxo.new")?;
    let mut store = Store::new(&ENGINE, Ctx::default());
    let provider_instance = provider.instantiate(&mut store).await?;
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    let context_handle = store.data_mut().table.push(Arc::clone(&context))?;
    let context_handle = context_handle.try_into_resource_any(&mut store)?;
    let utxo = provider_instance
        .call_utxo_main(
            &mut store,
            &export,
            &constructor,
            context,
            [Val::Resource(context_handle)],
        )
        .await?;
    let handle = store.data_mut().table.push(utxo)?;
    let handle = handle.try_into_resource_any(&mut store)?;

    let consumer_instance = consumer.instantiate(&mut store).await?;
    let mut results = [Val::Bool(false)];
    consumer_instance
        .call_coordination_script(&mut store, &script, [Val::Resource(handle)], &mut results)
        .await?;
    ensure!(
        store.data().starstream.instance_stack.is_empty()
            && store.data().starstream.effect_stack.is_empty(),
        "the call left a live instance or effect stack",
    );
    match results {
        [Val::S32(value)] => Ok(value),
        _ => bail!("unexpected borrowed ABI call result {results:?}"),
    }
}
