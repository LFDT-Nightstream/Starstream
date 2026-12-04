//! Shared harness: compile a Starstream contract, run one of its coordination
//! scripts on `starstream-runtime-next` under Neo-Wasm's single-step tracer,
//! and normalize and decode every core instance's trace.

// Each integration test binary uses a different subset of this module.
#![allow(dead_code)]

mod compile;
pub use compile::{compile_component, compile_contract};

use std::pin::Pin;
use std::sync::{Arc, Mutex};

use neo_math::F;
use neo_wasm::comm_chain::{CommChainState, fold_event_blocks};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments};
use starstream_interleaving_spec::interleaver::{InterleavedTransaction, interleave_transaction};
use starstream_interleaving_spec::{Trace, events};
use starstream_proving_runtime::{
    ComponentTemplates, build_component_templates, decode_tagged_blocks, enable_tracing,
    register_tracing_component,
};
use starstream_runtime::{
    Contract, ContractLookup, Host, StarstreamCtx, StorageExport, Token, Utxo, UtxoExport, bindings,
};
use starstream_types::encode_digest;
use wasmtime::component::{Component, Resource, ResourceTable, Val, types};
use wasmtime::error::Context as _;
use wasmtime::{AsContextMut, Engine, Store, StoreContextMut, bail};

pub const MINIMAL_METHOD_CALL: &str = r#"
    abi MethodCall {
        fn accept(value: u64);
    }

    utxo MethodCallUtxo {
        main fn new(initial: u64) {
            yield(MethodCall);
        }

        impl MethodCall {
            fn accept(pub value: u64) {
            }
        }
    }

    script fn example() {
        let instance = MethodCallUtxo::new(55);
        instance.accept(13);
    }
"#;

pub const STORAGE_COUNTER: &str = r#"
    abi Counter {
        fn add(value: u64);
    }

    utxo CounterUtxo {
        storage { let mut count: u64; }

        main fn new(pub initial: u64) {
            count = initial;
            yield(Counter);
        }

        impl Counter {
            fn add(pub value: u64) {
                count = count + value;
            }
        }
    }

    script fn example() {
        let counter = CounterUtxo::new(55);
        counter.add(13);
    }
"#;

pub const SCORE: &str = include_str!("../../../examples/score.star");

pub const DISTINCT_UTXO_TYPES: &str = r#"
    abi Finishable {
        fn bump();
        fn finish();
    }
    abi Resettable {
        fn advance();
        fn reset();
    }
    utxo FinishableCounter {
        storage { let mut count: u64; }
        main fn new(pub initial: u64) {
            count = initial;
            yield(Finishable);
        }
        impl Finishable {
            fn bump() { count = count + 1; }
            fn finish() { resume; }
        }
    }
    utxo ResettableCounter {
        storage { let mut value: u64; }
        main fn new(pub initial: u64) {
            value = initial;
            yield(Resettable);
        }
        impl Resettable {
            fn advance() { value = value + 1; }
            fn reset() { value = 0; }
        }
    }
    script fn example() {
        let a = FinishableCounter::new(10);
        let b = ResettableCounter::new(20);
        a.bump();
        b.advance();
        a.bump();
        b.reset();
        b.advance();
    }
"#;

pub const MULTI_UTXO: &str = r#"
    abi Counter {
        fn increment();
        fn finish();
    }

    utxo CounterUtxo {
        storage { let mut count: u64; }

        main fn new(pub initial: u64) {
            count = initial;
            yield(Counter);
        }

        impl Counter {
            fn increment() {
                count = count + 1;
            }
            fn finish() {
                resume;
            }
        }
    }

    script fn example() {
        let a = CounterUtxo::new(10);
        let b = CounterUtxo::new(20);
        let c = CounterUtxo::new(30);
        c.increment();
        a.increment();
        b.finish();
    }
"#;

pub struct NoopContractLookup;

impl<T> ContractLookup<T> for NoopContractLookup {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<T>> {
        bail!("contract with external_id `{external_id}` unknown")
    }
}

#[derive(Debug, Default)]
pub struct UtxoCtx {
    pub methods: Vec<(u64, u64, u64, u64)>,
}

#[derive(Default)]
pub struct Ctx {
    table: ResourceTable,
    starstream: StarstreamCtx,
    traces: neo_wasm::WasmtimeTraceRegistry,
    pub(crate) minted: Vec<Token>,
    /// Every UTXO constructed during the script, in allocation order.
    pub(crate) created: Vec<Utxo<Arc<Mutex<UtxoCtx>>>>,
}

impl bindings::starstream::std::cardano::Host for Ctx {
    fn block_height(&mut self) -> wasmtime::Result<i64> {
        Ok(0)
    }

    fn current_slot(&mut self) -> wasmtime::Result<i64> {
        Ok(0)
    }
}

impl bindings::starstream::std::ledger::Host for Ctx {
    fn assert_transaction_signed_by(
        &mut self,
        _key: bindings::starstream::std::ledger::PublicKey,
    ) -> wasmtime::Result<()> {
        // TODO: real implementation.
        Ok(())
    }
}

impl Host for Ctx {
    type UtxoContext = Arc<Mutex<UtxoCtx>>;

    fn table(&mut self) -> &mut ResourceTable {
        &mut self.table
    }

    fn starstream(&mut self) -> &mut StarstreamCtx {
        &mut self.starstream
    }

    async fn call_utxo_main<'a>(
        mut store: StoreContextMut<'a, Self>,
        _export: UtxoExport,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Self::UtxoContext,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Utxo<Self::UtxoContext>>> + Send + 'b>,
        > + Send,
    ) -> wasmtime::Result<Utxo<Self::UtxoContext>> {
        let cx = Self::UtxoContext::default();
        let utxo = f(&mut store, Arc::clone(&cx)).await?;
        store.data_mut().created.push(utxo.clone());
        Ok(utxo)
    }

    fn has_method(
        store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<bool> {
        let utxo = store.data().table.get(&utxo)?;
        Ok(utxo.context().lock().unwrap().methods.contains(&hash))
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
        let cx = store.data_mut().table.get_mut(&cx)?;
        cx.lock().unwrap().methods.push(hash);
        Ok(())
    }

    fn resume(
        mut store: StoreContextMut<Self>,
        cx: Resource<Self::UtxoContext>,
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        cx.lock().unwrap().methods.clear();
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

    async fn burn_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        token: Resource<Token>,
        burn: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Token>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
        + Send,
    ) -> wasmtime::Result<()> {
        let burned = store.data().table.get(&token)?;
        let resource = burned.resource();
        burn(&mut store, token).await?;
        store
            .data_mut()
            .minted
            .retain(|token| token.resource() != resource);
        Ok(())
    }

    fn drop_token(
        mut store: StoreContextMut<Self>,
        token: Resource<Token>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(token)?;
        Ok(())
    }

    fn emit_event(
        _store: StoreContextMut<Self>,
        _abi_name: &Arc<str>,
        _name: &Arc<str>,
        _ty: types::ComponentFunc,
        _params: &[Val],
    ) -> wasmtime::Result<()> {
        Ok(())
    }
}

impl neo_wasm::WasmTraceSink for Ctx {
    fn wasm_trace_registry(&self) -> &neo_wasm::WasmtimeTraceRegistry {
        &self.traces
    }

    fn wasm_trace_registry_mut(&mut self) -> &mut neo_wasm::WasmtimeTraceRegistry {
        &mut self.traces
    }
}

pub struct TracedInstance {
    pub entry_fref: u32,
    pub captured: Vec<neo_wasm::WasmtimeTraceStep>,
    pub trace: Vec<neo_wasm::WasmVmStep>,
    pub steps: Trace,
}

pub struct TracedExecution {
    /// The componentized contract that ran.
    pub wasm: Vec<u8>,
    pub templates: ComponentTemplates,
    pub artifacts: Arc<neo_wasm::WasmProgramArtifacts>,
    pub instances: Vec<TracedInstance>,
    pub transaction: InterleavedTransaction,
    pub commitments: TraceCommitments,
    pub storage: Vec<Vec<(String, Val)>>,
}

impl TracedExecution {
    pub fn semantic_traces(&self) -> Vec<Trace> {
        self.instances
            .iter()
            .map(|instance| instance.steps.clone())
            .collect()
    }
}

#[cfg(feature = "proof-tests")]
pub fn prepare_contract_verification(
    wasm: &[u8],
    script: &str,
    proof: &starstream_proving_runtime::TransactionProof,
) -> wasmtime::Result<starstream_proving_runtime::PreparedVerification> {
    use starstream_proving_runtime::{VerificationProgram, prepare_verification};

    let digest = <sha2::Sha256 as sha2::Digest>::digest(wasm).into();
    prepare_verification(
        &[VerificationProgram {
            wasm,
            coordination_exports: &[script],
            is_original_image: true,
            input_tokens: &[],
            input_utxos: &[],
            new_utxos: &[],
            new_tokens: &[],
            contract_digest: &digest,
        }],
        proof.instances.iter().map(|instance| instance.size),
    )
}

pub(crate) fn coroutine_id(transaction: &InterleavedTransaction, index: usize) -> u32 {
    if let Some(i) = transaction.utxos.iter().position(|p| p.0 == index) {
        CoroutineId::Utxo(i as u32)
    } else if let Some(i) = transaction.tokens.iter().position(|p| p.0 == index) {
        CoroutineId::Token(i as u32)
    } else {
        let i = transaction
            .coordinators
            .iter()
            .position(|p| p.0 == index)
            .expect("assigned process");
        CoroutineId::Coord(1 + i as u32)
    }
    .encoded()
}

pub fn encoded_chain(steps: &Trace) -> [u64; 4] {
    let blocks = steps
        .0
        .iter()
        .flat_map(events::encode)
        .map(|block| block.map(F::new))
        .collect::<Vec<_>>();
    fold_event_blocks(CommChainState::default(), &blocks).canonical_u64()
}

// the single contract has more than one utxo, so this does a linear scan to
// find the storage export
//
// TODO: maybe there is a more direct way of getting this
fn storage_export_for(
    contract: &Contract<Ctx>,
    utxo: &Utxo<Arc<Mutex<UtxoCtx>>>,
    mut store: StoreContextMut<'_, Ctx>,
) -> wasmtime::Result<StorageExport> {
    let instance = utxo.instance();
    for (name, export) in contract.utxos() {
        let export = export?;
        let (_, interface) = instance
            .get_export(store.as_context_mut(), None, name)
            .ok_or_else(|| wasmtime::format_err!("missing UTXO interface {name}"))?;
        let (_, resource) = instance
            .get_export(store.as_context_mut(), Some(&interface), "utxo")
            .ok_or_else(|| wasmtime::format_err!("missing UTXO resource in {name}"))?;
        if instance.get_resource(store.as_context_mut(), resource) == Some(utxo.resource().ty()) {
            return export
                .storage()
                .cloned()
                .ok_or_else(|| wasmtime::format_err!("{name} has no storage export"));
        }
    }
    bail!("no storage export matches the UTXO resource type")
}

/// Compile `source`, run its `script` coordination script under tracing, and
/// normalize and decode one trace per core instance in instantiation order.
pub async fn trace_coordination_script(
    source: &str,
    script: &str,
) -> wasmtime::Result<TracedExecution> {
    Ok(trace_coordination_script_with_registry(source, script)
        .await?
        .0)
}

pub async fn trace_coordination_script_with_registry(
    source: &str,
    script: &str,
) -> wasmtime::Result<(TracedExecution, neo_wasm::WasmtimeTraceRegistry)> {
    let wasm = compile_component(source)?;
    let digest = <sha2::Sha256 as sha2::Digest>::digest(&wasm).into();
    let mut engine_config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut engine_config);
    let engine = Engine::new(&engine_config)?;
    let component = Component::from_binary(&engine, &wasm)?;
    let contract = Contract::new(&component, &encode_digest(&digest), NoopContractLookup)?;
    let scripts = contract.coordination_script_names().collect::<Vec<_>>();
    let templates = build_component_templates(&wasm, &scripts, &digest)
        .map_err(|error| wasmtime::format_err!("failed to build templates: {error}"))?;
    let artifacts = Arc::new(
        neo_wasm::extract_first_component_core_program_artifacts(&wasm).map_err(|error| {
            wasmtime::format_err!("failed to extract program artifacts: {error}")
        })?,
    );
    let export = contract.get_coordination_script(script)?;

    let ctx = Ctx::default();

    let mut store = Store::new(&engine, ctx);
    register_tracing_component(store.data_mut(), &wasm, &templates.bindings)?;
    enable_tracing(&mut store)?;

    let instance = contract.instantiate(&mut store).await?;
    instance
        .call_coordination_script(&mut store, &export, [], [])
        .await?;

    // Finalization: the host reads the storage of every surviving UTXO (one
    // whose ABI is non-empty) in allocation order, which its `get-storage`
    // export publishes on the UTXO's own chain.
    let created = store.data().created.clone();
    let mut storage_records = Vec::new();
    for utxo in &created {
        if utxo.context().lock().unwrap().methods.is_empty() {
            continue;
        }
        let storage = storage_export_for(&contract, utxo, store.as_context_mut())?;
        storage_records.push(utxo.storage(&storage).call_get(&mut store).await?);
    }

    for token in store.data().minted.clone() {
        let mut matched = None;
        for (name, export) in contract.tokens() {
            let instance = token.instance();
            let (_, interface) = instance
                .get_export(&mut store, None, name)
                .context("missing token interface")?;
            let (_, resource) = instance
                .get_export(&mut store, Some(&interface), "token")
                .context("missing token resource")?;
            if instance.get_resource(&mut store, resource) == Some(token.resource().ty()) {
                matched = Some(export?);
                break;
            }
        }
        let export = matched.context("cannot find minted token storage")?;
        token.storage(export.storage()).call_get(&mut store).await?;
    }

    let ctx = store.into_data();
    let mut instances = Vec::new();
    for (instance_index, captured) in ctx
        .traces
        .instances()
        .map_err(|error| wasmtime::format_err!("trace capture failed: {error}"))?
    {
        let rows = captured.steps();
        let entry_fref = rows
            .first()
            .and_then(|row| row.current_function_ref)
            .ok_or_else(|| wasmtime::format_err!("core instance {instance_index} ran nothing"))?;
        let trace = neo_wasm::traces_from_wasmtime_steps_with_host_events(
            rows,
            captured.artifacts(),
            neo_wasm::CommChainState::default(),
        )
        .map_err(|error| wasmtime::format_err!("failed to normalize trace: {error}"))?;
        let absorbed = neo_wasm::comm_chain::absorbed_event_blocks(&trace);
        let words = absorbed.iter().map(|block| block.words).collect::<Vec<_>>();
        let steps = decode_tagged_blocks(&words, &mut std::iter::empty())
            .map_err(|error| wasmtime::format_err!("failed to decode blocks: {error}"))?;
        instances.push(TracedInstance {
            entry_fref,
            captured: rows.to_vec(),
            trace,
            steps,
        });
    }
    let semantic = instances
        .iter()
        .map(|instance| instance.steps.clone())
        .collect::<Vec<_>>();
    let transaction = interleave_transaction(&semantic)
        .map_err(|error| wasmtime::format_err!("failed to interleave traces: {error}"))?;

    // Host-call commitment cross-check: the chain Neo-Wasm proves for each
    // instance must be the fold of the specification's encoding of the steps
    // we decoded from it.
    let mut commitments = TraceCommitments::new();
    for (index, instance) in instances.iter().enumerate() {
        let Some(last) = instance.trace.last() else {
            bail!("core instance {index} has an empty normalized trace");
        };
        let chain = last.state_after.comm_chain;
        let expected = encoded_chain(&instance.steps);
        if chain != expected {
            bail!(
                "core instance {index}: Neo-Wasm's event chain {chain:?} is not the fold of the \
                 decoded steps' specification encoding {expected:?}"
            );
        }
        commitments.insert(coroutine_id(&transaction, index), chain);
    }

    Ok((
        TracedExecution {
            wasm,
            templates,
            artifacts,
            instances,
            transaction,
            commitments,
            storage: storage_records,
        },
        ctx.traces,
    ))
}

/// Expected count and suspended constructor state for STORAGE_COUNTER, run
/// through `entry`.
pub fn storage_counter_statement(
    entry: starstream_interleaving_spec::EntryCall,
) -> starstream_interleaving_spec::TransactionStatement {
    use starstream_interleaving_spec::{OutputUtxo, TransactionStatement};
    use starstream_proving_runtime::{flat_value_root, method_hash_from_name};
    use wasmparser::ValType::{I32, I64};
    TransactionStatement {
        input_tokens: Vec::new(),
        output_tokens: Vec::new(),
        signers: Default::default(),
        entry,
        inputs: vec![],
        outputs: vec![OutputUtxo {
            utxo: 0,
            // yield, count, saved context, saved initial argument, saved resource.
            storage: flat_value_root(&[I32, I64, I32, I64, I32], &[1, 68, 1, 55, 2]),
            methods: vec![method_hash_from_name("add")],
        }],
    }
}

/// Check each program's memory accesses before recursive preprocessing.
pub fn check_wasm_memory(execution: &TracedExecution) -> wasmtime::Result<()> {
    let layout = neo_wasm::build_wasm_relation_layout();
    let mut preload = neo_wasm::preload_from_program_artifacts(&execution.artifacts);
    neo_wasm::memory_semantics::preload_host_event_tables(
        &mut preload,
        &execution.templates.bindings,
        &execution.artifacts,
    );
    for (index, instance) in execution.instances.iter().enumerate() {
        let witnesses = instance
            .trace
            .iter()
            .map(neo_wasm::witness_builder::build_witness_vector)
            .collect::<Result<Vec<_>, _>>()
            .map_err(|error| wasmtime::format_err!("Wasm instance {index}: {error}"))?;
        neo_wasm::sanity_check_memory_rows(layout, &witnesses, &preload)
            .map_err(|error| wasmtime::format_err!("Wasm instance {index}: {error}"))?;
    }
    Ok(())
}

pub fn check_wasm_constraints(execution: &TracedExecution) -> wasmtime::Result<()> {
    check_wasm_memory(execution)?;
    let relation = neo_wasm::build_wasm_relation()
        .map_err(|error| wasmtime::format_err!("Wasm relation: {error}"))?;
    for (instance_index, instance) in execution.instances.iter().enumerate() {
        for (row_index, row) in instance.trace.iter().enumerate() {
            let witness =
                neo_wasm::witness_builder::build_witness_vector(row).map_err(|error| {
                    wasmtime::format_err!(
                        "Wasm instance {instance_index}, row {row_index}: {error}"
                    )
                })?;
            let (public, private) = witness.split_at(relation.r1cs().public_input_count());
            neo_ccs::check_ccs_rowwise_zero(relation.r1cs().structure(), public, private).map_err(
                |error| {
                    wasmtime::format_err!(
                        "Wasm instance {instance_index}, row {row_index}: {error}"
                    )
                },
            )?;
            neo_wasm::audit_operation_witness(&witness).map_err(|error| {
                wasmtime::format_err!("Wasm instance {instance_index}, row {row_index}: {error}")
            })?;
        }
    }
    Ok(())
}

/// Prove each Wasm instance with Nebula after the fast diagnostic checks.
pub fn prove_wasm_instances(execution: &TracedExecution) -> wasmtime::Result<()> {
    use neo_wasm::nebula::WasmSize;
    use nightstream::nebula::Circuit;

    check_wasm_constraints(execution)?;
    let mut preload = neo_wasm::preload_from_program_artifacts(&execution.artifacts);
    neo_wasm::memory_semantics::preload_host_event_tables(
        &mut preload,
        &execution.templates.bindings,
        &execution.artifacts,
    );
    let mut compiled = std::collections::BTreeMap::new();
    for (index, instance) in execution.instances.iter().enumerate() {
        let entry_pc = execution
            .templates
            .program_tables
            .function_entries
            .iter()
            .find(|&&(fref, _)| fref == u64::from(instance.entry_fref))
            .map(|&(_, pc)| pc)
            .ok_or_else(|| wasmtime::format_err!("missing entry function"))?;
        let initial = neo_wasm::host_event_top_level_initial_state(
            &execution.templates.program_tables,
            entry_pc,
            &execution.templates.bindings,
            instance.entry_fref,
            CommChainState::default(),
        )?;
        assert_eq!(instance.trace[0].state_before, initial);
        let size = WasmSize::for_run(&preload, &instance.trace)?;
        let app = size.application()?;
        let program = app.program(&preload)?;
        let segments = size
            .segments(&instance.trace)?
            .collect::<Result<Vec<_>, _>>()?;
        eprintln!(
            "Wasm instance {index}: {} rows, {size:?}, {} segments",
            instance.trace.len(),
            segments.len()
        );
        // A size is one circuit, whatever the program, so instances of the
        // same size share its compiled prover, verifier and compression keys.
        let (prover, verifier, setup, key) = match compiled.entry(size) {
            std::collections::btree_map::Entry::Occupied(entry) => {
                eprintln!("Wasm instance {index}: reusing the {size:?} circuit");
                entry.into_mut()
            }
            std::collections::btree_map::Entry::Vacant(entry) => {
                let started = std::time::Instant::now();
                eprintln!("Wasm instance {index}: compiling circuit");
                let circuit = Circuit::compile(size.geometry(), app)?;
                eprintln!(
                    "Wasm instance {index}: circuit compiled in {:?}, {:?}",
                    started.elapsed(),
                    circuit.application_size()
                );
                // The supplied Wasm profiles support this statistical-security minimum.
                let started = std::time::Instant::now();
                let prover = circuit.prover(proof_engine(), 109)?;
                let verifier = circuit.verifier(proof_engine(), 109)?;
                eprintln!(
                    "Wasm instance {index}: prover and verifier prepared in {:?}",
                    started.elapsed()
                );
                let started = std::time::Instant::now();
                let setup = prover.compression_setup()?;
                let key = verifier.compression_key()?;
                eprintln!(
                    "Wasm instance {index}: compression setup in {:?}",
                    started.elapsed()
                );
                entry.insert((prover, verifier, setup, key))
            }
        };
        let mut run = prover.start(&program, initial)?;
        for (segment_index, segment) in segments.iter().enumerate() {
            let started = std::time::Instant::now();
            eprintln!("Wasm instance {index}: proving segment {segment_index}");
            run.segment(segment)?;
            eprintln!(
                "Wasm instance {index}: segment {segment_index} proved in {:?}",
                started.elapsed()
            );
        }
        let proof = run.finish()?;
        let final_state = instance.trace.last().expect("nonempty trace").state_after;
        assert!(final_state.is_terminal() && !final_state.trapped);
        assert_eq!(
            final_state.comm_chain,
            execution.commitments[&coroutine_id(&execution.transaction, index)]
        );
        let started = std::time::Instant::now();
        eprintln!("Wasm instance {index}: verifying proof");
        verifier.verify(&program, &initial, &final_state, &proof)?;
        eprintln!("Wasm instance {index}: verified in {:?}", started.elapsed());
        let mut changed = final_state;
        changed.comm_chain[0] ^= 1;
        assert!(
            verifier
                .verify(&program, &initial, &changed, &proof)
                .is_err()
        );
        let started = std::time::Instant::now();
        let compressed = prover.compress(&proof, setup)?;
        eprintln!(
            "Wasm instance {index}: compressed in {:?}",
            started.elapsed()
        );
        let started = std::time::Instant::now();
        verifier.verify_final(&program, &initial, &final_state, key, &compressed)?;
        eprintln!(
            "Wasm instance {index}: compressed proof verified in {:?}",
            started.elapsed()
        );
        assert!(
            verifier
                .verify_final(&program, &initial, &changed, key, &compressed)
                .is_err()
        );
    }
    Ok(())
}

/// Explicit test engine selection; Metal never silently falls back to CPU.
pub fn proof_engine() -> nightstream::Engine {
    if cfg!(feature = "metal") {
        nightstream::Engine::Metal
    } else {
        nightstream::Engine::Optimized
    }
}
