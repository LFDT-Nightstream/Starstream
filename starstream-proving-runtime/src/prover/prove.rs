//! Compressed Wasm instance proofs linked by an interleaving proof.
//!
//! Verification uses independently prepared programs and entry states.
//! The caller still authenticates the component bytes and transaction statement.

mod joint;
mod wasm;
mod wire;
pub use joint::{
    EncodedJointTransactionProof, JointProofTimings, JointTransactionProof, JointTransactionProver,
    JointWasmInstance,
};
pub use wasm::{WasmProof, WasmProofContext};
pub use wire::EncodedTransactionProof;

use std::collections::{BTreeMap, VecDeque};
use std::sync::Arc;
use std::thread::{ScopedJoinHandle, scope};
use std::time::{Duration, Instant};

use pgl_application::nebula;
use pgl_starstream::live::{self, ProverOptions};
use pgl_wasm::nebula::{WasmApplication, WasmSize, WasmStep};
use pgl_wasm::{CommChainState, WasmStepState, WasmVmStep, WasmtimeTraceState};
use starstream_interleaving_prover::proving::{
    CompressedInterleavingProof, InterleavingProver, InterleavingVerifier, Limits, ProofConfig,
    ProvingError, method_dictionary,
};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments, Unsatisfied};
use starstream_interleaving_spec::interleaver::InterleavedTransaction;
use starstream_interleaving_spec::{MethodHash, TransactionStatement};
use std::path::PathBuf;
use wasmtime::error::Context as _;
use wasmtime::{bail, ensure};

use crate::{CapturedExecution, PreparedVerification};

/// Interleaving rows of one proof step.
const BATCH_SIZE: usize = 16;

const MAX_CONCURRENT_WASM_PROOFS: usize = 2;

/// Proving backend requested by the caller. A prover keeps the backend that it starts with, and
/// that backend's failure is an error.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Engine {
    /// The fastest backend that opens on this host: Metal, or else the CPU.
    #[default]
    Auto,
    Metal,
    Cuda,
}

impl Engine {
    fn options(self) -> ProverOptions {
        ProverOptions {
            engine: match self {
                Self::Metal => live::Engine::Metal,
                Self::Auto | Self::Cuda => live::Engine::Auto,
            },
            ..Default::default()
        }
    }

    fn require_supported(self) -> wasmtime::Result<()> {
        match self {
            Self::Auto => Ok(()),
            Self::Metal
                if cfg!(all(
                    feature = "metal",
                    target_os = "macos",
                    target_arch = "aarch64"
                )) =>
            {
                Ok(())
            }
            Self::Metal => bail!("Metal requires the metal feature and an Apple Silicon Mac"),
            Self::Cuda => bail!("the CUDA engine is not connected to this crate"),
        }
    }
}

fn package(name: &str) -> wasmtime::Result<PathBuf> {
    std::env::var_os(name)
        .map(PathBuf::from)
        .with_context(|| format!("missing trusted package directory {name}"))
}

struct InterleavingResult {
    proof: CompressedInterleavingProof,
    proving: Duration,
    compression: Duration,
}

fn prove_finalized(
    interleaving: &InterleavingProver,
    transaction: &InterleavedTransaction,
) -> wasmtime::Result<(TraceCommitments, InterleavingResult)> {
    let started = Instant::now();
    let (proof, roots, compression) = interleaving
        .prove_with_finalized_roots(&transaction.trace, &transaction.statement)
        .map_err(wasmtime::Error::from_anyhow)
        .context("failed to prove the interleaving")?;
    Ok((
        roots,
        InterleavingResult {
            proof,
            proving: started.elapsed() - compression,
            compression,
        },
    ))
}

/// A core Wasm instance proof and its verification inputs.
pub struct WasmInstanceProof {
    /// The packed coroutine id whose trace commitment this instance proves.
    pub coroutine: u32,
    pub size: WasmSize,
    program: nebula::Program,
    initial: WasmStepState,
    last: WasmStepState,
    proof: WasmProof,
}

impl WasmInstanceProof {
    fn uses_circuit(&self, (size, rom): &CircuitId) -> bool {
        self.size == *size && nebula::live::program_images(&self.program).0 == rom
    }
}

pub struct TransactionProof {
    pub instances: Vec<WasmInstanceProof>,
    pub interleaving: CompressedInterleavingProof,
    methods: Vec<MethodHash>,
}

/// Compressed proof sizes in bytes, excluding copied verification inputs.
#[derive(Clone, Debug)]
pub struct ProofSizes {
    /// One entry per Wasm instance, in instance order.
    pub wasm: Vec<usize>,
    pub interleaving: usize,
}

impl ProofSizes {
    pub fn total(&self) -> usize {
        self.wasm.iter().sum::<usize>() + self.interleaving
    }
}

impl TransactionProof {
    /// Round-trip compressed proofs through bytes and report their sizes.
    ///
    /// Programs, Wasm states, coroutine metadata, and the method dictionary
    /// are copied, not serialized; this is not a transaction wire format.
    pub fn through_bytes(&self) -> wasmtime::Result<(Self, ProofSizes)> {
        let mut sizes = ProofSizes {
            wasm: Vec::with_capacity(self.instances.len()),
            interleaving: 0,
        };
        let mut instances = Vec::with_capacity(self.instances.len());
        for instance in &self.instances {
            let bytes = instance.proof.to_bytes()?;
            sizes.wasm.push(bytes.len());
            instances.push(WasmInstanceProof {
                coroutine: instance.coroutine,
                size: instance.size,
                program: instance.program.clone(),
                initial: instance.initial,
                last: instance.last,
                proof: WasmProof::from_bytes(&bytes)?,
            });
        }
        let bytes = self
            .interleaving
            .to_bytes()
            .map_err(wasmtime::Error::from_anyhow)?;
        sizes.interleaving = bytes.len();
        Ok((
            Self {
                instances,
                interleaving: CompressedInterleavingProof::from_bytes(&bytes)
                    .map_err(wasmtime::Error::from_anyhow)?,
                methods: self.methods.clone(),
            },
            sizes,
        ))
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct ProofPhaseTimings {
    /// Circuit and compression-key setup, including cache lookups.
    pub setup: Duration,
    /// WASM proving excludes construction of the input segments on both cold and reused circuits.
    pub proving: Duration,
    pub compression: Duration,
}

#[derive(Clone, Debug)]
pub struct WasmProofTimings {
    pub coroutine: CoroutineId,
    pub size: WasmSize,
    pub circuit_reused: bool,
    pub phases: ProofPhaseTimings,
}

#[derive(Clone, Debug, Default)]
pub struct ProofTimings {
    pub wasm: Vec<WasmProofTimings>,
    pub interleaving: ProofPhaseTimings,
    pub interleaving_circuit_reused: bool,
    /// Sum of the component phases, including phases that ran at the same time.
    pub total: ProofPhaseTimings,
    /// Elapsed time for proving and compression, including worker scheduling.
    pub prove_compress_wall: Duration,
}

impl ProofPhaseTimings {
    fn accumulate(&mut self, other: Self) {
        self.setup += other.setup;
        self.proving += other.proving;
        self.compression += other.compression;
    }
}

type CircuitId = (WasmSize, Vec<u32>);

fn circuit_id(size: WasmSize, program: &nebula::Program) -> CircuitId {
    (size, nebula::live::program_images(program).0.to_vec())
}

struct WasmInput {
    index: u32,
    size: WasmSize,
    program: nebula::Program,
    initial: WasmStepState,
    last: WasmStepState,
    trace: Vec<WasmVmStep>,
}

struct ProvedInstance {
    proof: WasmInstanceProof,
    timings: WasmProofTimings,
    preparation: Duration,
}

impl WasmInput {
    /// `loaded` returns the application of a size that the caller has built already.
    fn from_capture<'a>(
        index: u32,
        captured: &WasmtimeTraceState,
        loaded: impl FnOnce(WasmSize) -> Option<&'a WasmApplication>,
    ) -> wasmtime::Result<Self> {
        let artifacts = captured.artifacts();
        let trace = pgl_wasm::traces_from_wasmtime_steps_with_host_events(
            captured.steps(),
            artifacts,
            CommChainState::default(),
        )
        .map_err(|error| wasmtime::format_err!("failed to normalize instance {index}: {error}"))?;
        let last = trace
            .last()
            .with_context(|| format!("instance {index} ran nothing"))?
            .state_after;
        ensure!(
            last.is_terminal() && !last.trapped,
            "instance {index} did not run to completion"
        );

        let mut preload = pgl_wasm::preload_from_program_artifacts(artifacts);
        pgl_wasm::memory_semantics::preload_host_event_tables(
            &mut preload,
            &artifacts.host_event_bindings,
            artifacts,
        );
        let entry_fref = captured
            .steps()
            .first()
            .and_then(|row| row.current_function_ref)
            .with_context(|| format!("instance {index} has no entry function"))?;
        let entry_pc = artifacts
            .tables
            .function_entries
            .iter()
            .find(|&&(fref, _)| fref == u64::from(entry_fref))
            .map(|&(_, pc)| pc)
            .with_context(|| format!("instance {index} enters an unknown function"))?;
        let initial = pgl_wasm::host_event_top_level_initial_state(
            &artifacts.tables,
            entry_pc,
            &artifacts.host_event_bindings,
            entry_fref,
            CommChainState::default(),
        )
        .map_err(|error| wasmtime::format_err!("instance {index}: {error}"))?;
        ensure!(
            trace[0].state_before == initial,
            "instance {index} does not start at its entry function"
        );

        let size = WasmSize::for_run(&preload, &trace)
            .map_err(|error| wasmtime::format_err!("instance {index}: {error}"))?;
        let program = match loaded(size) {
            Some(application) => application.program(&preload)?,
            None => size.application()?.program(&preload)?,
        };
        Ok(Self {
            index,
            size,
            program,
            initial,
            last,
            trace,
        })
    }

    fn segments(
        &self,
    ) -> wasmtime::Result<impl Iterator<Item = wasmtime::Result<Vec<WasmStep>>> + '_> {
        let index = self.index;
        Ok(self.size.segments(&self.trace)?.map(move |segment| {
            segment.map_err(|error| wasmtime::format_err!("instance {index}: {error}"))
        }))
    }

    fn prove(
        self,
        circuit: &WasmProofContext,
        mut timings: WasmProofTimings,
    ) -> wasmtime::Result<ProvedInstance> {
        let cpu = protogalattice::Cpu::default().with_threads(rayon::current_num_threads());
        let run = circuit.fold(
            &cpu,
            &self.program,
            self.initial,
            self.last,
            self.segments()?,
        )?;
        drop(self.trace);
        timings.phases.proving = run.proving;
        let started = Instant::now();
        let preparation = run.preparation;
        let proof = run.compress()?;
        timings.phases.compression = started.elapsed();
        Ok(ProvedInstance {
            proof: WasmInstanceProof {
                coroutine: timings.coroutine.encoded(),
                size: self.size,
                program: self.program,
                initial: self.initial,
                last: self.last,
                proof,
            },
            timings,
            preparation,
        })
    }
}

fn join<T>(worker: ScopedJoinHandle<'_, T>) -> T {
    worker
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
}

/// Reuse across transactions to amortize circuit compilation and key setup.
pub struct TransactionProver {
    engine: Engine,
    wasm: BTreeMap<CircuitId, Arc<WasmProofContext>>,
    interleaving: Option<Arc<InterleavingProver>>,
    interleaving_verifier: Option<InterleavingVerifier>,
    wasm_verifiers: BTreeMap<CircuitId, pgl_starstream::live::RunVerifier>,
}

impl TransactionProver {
    pub fn new(engine: Engine) -> Self {
        Self {
            engine,
            wasm: BTreeMap::new(),
            interleaving: None,
            interleaving_verifier: None,
            wasm_verifiers: BTreeMap::new(),
        }
    }

    fn wasm_circuit(&mut self, input: &WasmInput) -> wasmtime::Result<&Arc<WasmProofContext>> {
        let key = circuit_id(input.size, &input.program);
        let shared = self
            .wasm
            .iter()
            .find(|((size, _), _)| *size == input.size)
            .map(|(_, circuit)| Arc::clone(circuit));
        Ok(match self.wasm.entry(key) {
            std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::btree_map::Entry::Vacant(entry) => {
                self.wasm_verifiers.remove(entry.key());
                let context = WasmProofContext::load(
                    input.size,
                    &input.program,
                    self.engine.options(),
                    shared.as_ref().map(|c| &c.prover),
                )?;
                entry.insert(Arc::new(context))
            }
        })
    }

    fn interleaving(
        &mut self,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> wasmtime::Result<&InterleavingProver> {
        if self.interleaving.is_none() {
            let config = ProofConfig::for_limits(Limits::SMALL_DEFAULTS, BATCH_SIZE)?;
            self.interleaving_verifier = None;
            let context = InterleavingProver::new(
                config,
                &package("PGL_LIVE_FPRIME")?,
                methods,
                statement,
                self.engine.options(),
            )
            .map_err(wasmtime::Error::from_anyhow)?;
            self.interleaving = Some(Arc::new(context));
        }
        Ok(self.interleaving.as_deref().expect("initialized above"))
    }

    /// `execution` must have been decoded from `registry`.
    pub fn prove(
        &mut self,
        registry: &pgl_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
    ) -> wasmtime::Result<(TransactionProof, ProofTimings)> {
        self.engine.require_supported()?;
        let mut timings = ProofTimings::default();
        let transaction = &execution.transaction;
        let captured = captured_instances(registry, execution)?;
        let mut instances = Vec::with_capacity(captured.len());
        let methods = method_dictionary(&transaction.trace);
        let started = Instant::now();
        if let Some(context) = &self.interleaving
            && !context
                .matches(&methods, &transaction.statement)
                .map_err(wasmtime::Error::from_anyhow)?
        {
            self.interleaving = None;
        }
        timings.interleaving.setup = started.elapsed();
        let cached = self
            .interleaving
            .as_ref()
            .filter(|_| !captured.is_empty() && rayon::current_thread_index().is_none())
            .cloned();
        let mut early_interleaving = None;
        let mut proof_wall = Duration::ZERO;
        let mut inputs = captured.into_iter();
        let count = inputs.len();
        let leading = if cached.is_some() {
            count.saturating_sub(MAX_CONCURRENT_WASM_PROOFS)
        } else {
            0
        };
        let mut all_reused = true;
        for (count, tail) in [(leading, false), (count - leading, true)] {
            if count == 0 {
                continue;
            }
            let context = cached.as_ref().filter(|_| tail && all_reused);
            let started = Instant::now();
            let pools = context.and_then(|_| {
                let share = if leading == 0 { 16 } else { 18 };
                let threads = std::num::NonZeroUsize::new(
                    rayon::current_num_threads()
                        .saturating_mul(share)
                        .div_ceil(30),
                )?;
                let pool = || {
                    rayon::ThreadPoolBuilder::new()
                        .num_threads(threads.get())
                        .build()
                        .ok()
                };
                pool().zip(pool())
            });
            let pools = pools.as_ref();
            scope(|workers| -> wasmtime::Result<()> {
                let mut early = context.map(|context| {
                    workers.spawn(move || {
                        let job = || prove_finalized(context, transaction);
                        match pools {
                            Some((_, pool)) => pool.install(job),
                            None => job(),
                        }
                    })
                });
                let mut overlap = early.is_some();
                let mut pending: VecDeque<ScopedJoinHandle<'_, _>> = VecDeque::new();
                let mut record = |instance: ProvedInstance| {
                    timings.total.accumulate(instance.timings.phases);
                    timings.wasm.push(instance.timings);
                    instances.push(instance.proof);
                };
                let mut wasm_result =
                    inputs
                        .by_ref()
                        .take(count)
                        .try_for_each(|((index, captured), coroutine)| {
                            let input = WasmInput::from_capture(index, captured, |size| {
                                self.wasm
                                    .iter()
                                    .find(|((loaded, _), _)| *loaded == size)
                                    .map(|(_, circuit)| &circuit.application)
                            });
                            let circuit_reused = input.as_ref().is_ok_and(|input| {
                                self.wasm
                                    .contains_key(&circuit_id(input.size, &input.program))
                            });
                            if !circuit_reused {
                                all_reused = false;
                                while let Some(worker) = pending.pop_front() {
                                    record(join(worker)?);
                                }
                                if let Some(worker) = early.take() {
                                    early_interleaving = Some(worker.join());
                                    proof_wall += started.elapsed();
                                }
                                overlap = false;
                            }
                            let input = input?;
                            let started = Instant::now();
                            let circuit = Arc::clone(self.wasm_circuit(&input)?);
                            let timing = WasmProofTimings {
                                coroutine,
                                size: input.size,
                                circuit_reused,
                                phases: ProofPhaseTimings {
                                    setup: started.elapsed(),
                                    ..Default::default()
                                },
                            };
                            let job = move || input.prove(&circuit, timing);
                            if overlap {
                                pending.push_back(workers.spawn(move || match pools {
                                    Some((pool, _)) => pool.install(job),
                                    None => job(),
                                }));
                            } else {
                                let started = Instant::now();
                                let result = job()?;
                                let elapsed = started.elapsed();
                                proof_wall += if tail || !all_reused {
                                    elapsed - result.preparation
                                } else {
                                    elapsed
                                };
                                record(result);
                            }
                            Ok(())
                        });
                for worker in pending {
                    let joined = worker.join();
                    if wasm_result.is_ok() {
                        wasm_result = joined
                            .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
                            .map(&mut record);
                    }
                }
                if let Some(worker) = early {
                    early_interleaving = Some(worker.join());
                    proof_wall += started.elapsed();
                }
                wasm_result
            })
            .inspect_err(|_| self.wasm.clear())?;
        }
        self.wasm
            .retain(|key, _| instances.iter().any(|instance| instance.uses_circuit(key)));
        timings.interleaving_circuit_reused = self.interleaving.is_some();
        let started = Instant::now();
        let interleaving = self.interleaving(&methods, &transaction.statement)?;
        timings.interleaving.setup += started.elapsed();

        let result = match early_interleaving {
            Some(result) => {
                let (finalized, result) =
                    result.unwrap_or_else(|panic| std::panic::resume_unwind(panic))?;
                if finalized.len() != instances.len()
                    || instances.iter().any(|instance| {
                        finalized.get(&instance.coroutine) != Some(&instance.last.comm_chain)
                    })
                {
                    return Err(ProvingError::Circuit(
                        Unsatisfied::TransactionCommitment.into(),
                    ))
                    .context("failed to prove the interleaving");
                }
                result
            }
            None => {
                let roots = trace_commitments(&instances);
                let started = Instant::now();
                let (proof, compression) = interleaving
                    .prove_timed(&transaction.trace, &transaction.statement, &roots)
                    .map_err(wasmtime::Error::from_anyhow)
                    .context("failed to prove the interleaving")?;
                let result = InterleavingResult {
                    proof,
                    proving: started.elapsed() - compression,
                    compression,
                };
                proof_wall += started.elapsed();
                result
            }
        };
        let proof = result.proof;
        timings.prove_compress_wall = proof_wall;
        timings.interleaving.proving = result.proving;
        timings.interleaving.compression = result.compression;

        timings.total.accumulate(timings.interleaving);

        Ok((
            TransactionProof {
                instances,
                interleaving: proof,
                methods,
            },
            timings,
        ))
    }

    /// Verify against independently prepared programs and the expected statement.
    pub fn verify(
        &mut self,
        proof: &TransactionProof,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<()> {
        self.engine.require_supported()?;
        check_resource_programs(
            expected,
            statement,
            proof.instances.iter().map(|instance| instance.coroutine),
        )?;
        self.wasm_verifiers.retain(|key, _| {
            proof
                .instances
                .iter()
                .any(|instance| instance.uses_circuit(key))
        });
        for (index, instance) in proof.instances.iter().enumerate() {
            let (program, initial) = expected.instance(
                instance.coroutine,
                instance.size,
                &instance.program,
                &instance.initial,
            )?;
            ensure!(
                instance.last.is_terminal() && !instance.last.trapped,
                "instance {index} did not run to completion"
            );
            let key = circuit_id(instance.size, program);
            let verifier = match self.wasm.get(&key) {
                Some(circuit) => circuit.prover.verifier(),
                None => match self.wasm_verifiers.entry(key) {
                    std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
                    std::collections::btree_map::Entry::Vacant(entry) => {
                        entry.insert(wasm::verifier(instance.size, program)?)
                    }
                },
            };
            wasm::verify(verifier, program, *initial, instance.last, &instance.proof)
                .with_context(|| format!("instance {index} has an invalid proof"))?;
        }
        let roots = trace_commitments(&proof.instances);
        if roots.len() != proof.instances.len() {
            bail!("two instances claim the same coroutine");
        }
        let result = if let Some(prover) = &self.interleaving
            && prover
                .matches(&proof.methods, statement)
                .map_err(wasmtime::Error::from_anyhow)?
        {
            prover.verify(&proof.methods, &proof.interleaving, statement, &roots)
        } else {
            if let Some(verifier) = &self.interleaving_verifier
                && !verifier
                    .matches(&proof.methods, statement)
                    .map_err(wasmtime::Error::from_anyhow)?
            {
                self.interleaving_verifier = None;
            }
            let verifier = match &mut self.interleaving_verifier {
                Some(verifier) => verifier,
                slot @ None => slot.insert(
                    InterleavingVerifier::new(
                        ProofConfig::for_limits(Limits::SMALL_DEFAULTS, BATCH_SIZE)?,
                        &package("PGL_LIVE_FPRIME")?,
                        &proof.methods,
                        statement,
                    )
                    .map_err(wasmtime::Error::from_anyhow)?,
                ),
            };
            verifier.verify(&proof.methods, &proof.interleaving, statement, &roots)
        };
        result
            .map_err(wasmtime::Error::from_anyhow)
            .context("the interleaving proof is invalid")?;
        Ok(())
    }
}

/// Each input and token of the expected statement needs a verifier-selected program, and each
/// token needs one proved instance.
fn check_resource_programs(
    expected: &PreparedVerification,
    statement: &TransactionStatement,
    coroutines: impl Iterator<Item = u32>,
) -> wasmtime::Result<()> {
    ensure!(
        expected.input_count() == statement.inputs.len(),
        "missing verification program for a transaction input"
    );
    let token_count = statement.output_tokens.len();
    ensure!(
        expected.token_count() == token_count,
        "token program bindings must cover every output token"
    );
    ensure!(
        expected.input_token_count() == statement.input_tokens.len(),
        "token program bindings must cover exactly the transaction input tokens"
    );
    ensure!(
        coroutines
            .filter(|&coroutine| matches!(
                CoroutineId::from_packed(coroutine),
                Some(CoroutineId::Token(_))
            ))
            .count()
            == token_count,
        "missing or unexpected token instance"
    );
    Ok(())
}

type CapturedInstance<'a> = ((u32, &'a WasmtimeTraceState), CoroutineId);

/// The captured instances and their coroutine IDs, in capture order.
fn captured_instances<'a>(
    registry: &'a pgl_wasm::WasmtimeTraceRegistry,
    execution: &CapturedExecution,
) -> wasmtime::Result<Vec<CapturedInstance<'a>>> {
    let coroutines = coroutine_ids(execution)?;
    let captured = registry
        .instances()
        .map_err(|error| wasmtime::format_err!("trace capture failed: {error}"))?
        .collect::<Vec<_>>();
    // Checked before any proof: an instance captured after `execution`
    // was decoded must not be left out, and a missing one must not
    // shift the others onto the wrong coroutine.
    ensure!(
        captured.len() == coroutines.len(),
        "the registry holds {} instances but the execution has {} coroutines",
        captured.len(),
        coroutines.len()
    );
    Ok(captured.into_iter().zip(coroutines).collect())
}

/// Coroutine IDs in captured instance order.
fn coroutine_ids(execution: &CapturedExecution) -> wasmtime::Result<Vec<CoroutineId>> {
    let transaction = &execution.transaction;
    let mut ids = vec![None; execution.traces.len()];
    let utxos = (0..).map(CoroutineId::Utxo).zip(&transaction.utxos);
    // Coord(0) is the transaction context, so the entry script is Coord(1).
    let coordinators = (1..).map(CoroutineId::Coord).zip(&transaction.coordinators);
    let tokens = (0..).map(CoroutineId::Token).zip(&transaction.tokens);
    for (id, process) in utxos.chain(tokens).chain(coordinators) {
        let slot = ids
            .get_mut(process.0)
            .context("the interleaving names a trace that was not captured")?;
        ensure!(slot.is_none(), "one trace has two coroutine ids");
        *slot = Some(id);
    }
    ids.into_iter()
        .map(|id| id.context("a captured trace is not part of the transaction"))
        .collect()
}

fn trace_commitments(instances: &[WasmInstanceProof]) -> TraceCommitments {
    instances
        .iter()
        .map(|instance| (instance.coroutine, instance.last.comm_chain))
        .collect()
}
