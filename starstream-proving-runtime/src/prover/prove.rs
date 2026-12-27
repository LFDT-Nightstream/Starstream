//! One compressed argument for the transaction's Wasm runs and interleaving.
//! The caller authenticates the component bytes and transaction statement.

mod wire;
pub use wire::EncodedTransactionProof;

use std::collections::{BTreeMap, btree_map::Entry};
use std::time::{Duration, Instant};

use pgl_application::nebula;
use pgl_starstream::{
    Run,
    live::{
        self,
        application::{self, Execution},
    },
};
use pgl_wasm::nebula::{WasmApplication, WasmSize, WasmStep, state_words};
use pgl_wasm::{CommChainState, WasmStepState, WasmVmStep, WasmtimeTraceState};
use starstream_interleaving_prover::proving::{
    Limits, LiveInterleaving, ProofConfig, ProvingError, check_transaction_state, method_dictionary,
};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments, Unsatisfied};
use starstream_interleaving_spec::{MethodHash, TransactionStatement};
use std::path::PathBuf;
use wasmtime::error::Context as _;
use wasmtime::{bail, ensure};

use crate::{CapturedExecution, PreparedVerification};

/// Interleaving rows of one proof step.
const BATCH_SIZE: usize = 16;

/// Proving backend requested by the caller.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum Engine {
    #[default]
    Optimized,
    Metal,
    Cuda,
}

fn package(name: &str) -> wasmtime::Result<PathBuf> {
    std::env::var_os(name)
        .map(PathBuf::from)
        .with_context(|| format!("missing trusted package directory {name}"))
}

pub struct WasmInstance {
    pub coroutine: u32,
    pub size: WasmSize,
    program: nebula::Program,
    initial: WasmStepState,
    last: WasmStepState,
}

pub struct TransactionProof {
    pub instances: Vec<WasmInstance>,
    proof: live::TransactionProof,
    methods: Vec<MethodHash>,
}

impl TransactionProof {
    fn claims(&self) -> wasmtime::Result<(&live::RunClaim, &[live::RunClaim])> {
        let Some((interleaving, wasm)) = self.proof.runs.split_last() else {
            bail!("missing interleaving claim");
        };
        ensure!(
            wasm.len() == self.instances.len(),
            "wrong number of Wasm claims"
        );
        for (instance, claim) in self.instances.iter().zip(wasm) {
            ensure!(
                instance.last.is_terminal() && !instance.last.trapped,
                "Wasm execution did not finish successfully"
            );
            ensure!(
                application::canonical_state(&state_words(instance.last))? == claim.final_state,
                "unexpected final Wasm state"
            );
        }
        Ok((interleaving, wasm))
    }

    fn check_claims(&self, statement: &TransactionStatement) -> wasmtime::Result<()> {
        let (interleaving, _) = self.claims()?;
        let roots = trace_commitments(&self.instances);
        ensure!(
            roots.len() == self.instances.len(),
            "two instances claim the same coroutine"
        );
        check_transaction_state(&interleaving.final_state, statement, &roots)
            .map_err(wasmtime::Error::from_anyhow)
    }
}

/// Size of the compressed argument in bytes, excluding public claims.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ProofSizes {
    pub joint: usize,
}

impl ProofSizes {
    pub fn total(&self) -> usize {
        self.joint
    }
}

#[derive(Clone, Debug)]
pub struct ProofTimings {
    pub instances: usize,
    pub circuit_reused: bool,
    /// Load the joint circuit set or reuse it from a previous transaction.
    pub setup: Duration,
    /// Fold the prepared executions, excluding trace capture and input preparation.
    pub proving: Duration,
    pub compression: Duration,
}

struct WasmInput {
    index: u32,
    size: WasmSize,
    program: nebula::Program,
    initial: WasmStepState,
    last: WasmStepState,
    trace: Vec<WasmVmStep>,
}

impl WasmInput {
    fn from_capture(
        index: u32,
        captured: &WasmtimeTraceState,
        applications: &mut Applications,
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
        let program = applications.wasm(size)?.program(&preload)?;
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

    fn capture(
        self,
        application: &WasmApplication,
        coroutine: u32,
    ) -> wasmtime::Result<(WasmInstance, Execution)> {
        let start = application::run_start(&self.program, &state_words(self.initial))?;
        let mut run = nebula::live::Run::new(application.clone(), &self.program, self.initial);
        let mut steps = Vec::new();
        for segment in self.segments()? {
            steps.extend(run.steps(&segment?)?);
        }
        Ok((
            WasmInstance {
                coroutine,
                size: self.size,
                program: self.program,
                initial: self.initial,
                last: self.last,
            },
            Execution { start, steps },
        ))
    }
}

#[derive(Default)]
struct Applications {
    wasm: BTreeMap<WasmSize, WasmApplication>,
    interleaving: Option<LiveInterleaving>,
}

impl Applications {
    fn wasm(&mut self, size: WasmSize) -> wasmtime::Result<&WasmApplication> {
        Ok(match self.wasm.entry(size) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => entry.insert(size.application()?),
        })
    }

    fn interleaving(&mut self) -> wasmtime::Result<&LiveInterleaving> {
        Ok(match &mut self.interleaving {
            Some(app) => app,
            slot @ None => slot.insert(LiveInterleaving::new(ProofConfig::for_limits(
                Limits::SMALL_DEFAULTS,
                BATCH_SIZE,
            )?)?),
        })
    }
}

type WasmPrograms<'a> = BTreeMap<(WasmSize, &'a [u32]), &'a nebula::Program>;

#[derive(PartialEq, Eq)]
struct CircuitSet {
    wasm: Vec<(WasmSize, Vec<u32>)>,
    interleaving: Vec<u32>,
}

impl CircuitSet {
    fn new(programs: &WasmPrograms<'_>, interleaving: &nebula::Program) -> Self {
        Self {
            wasm: programs
                .keys()
                .map(|(size, rom)| (*size, rom.to_vec()))
                .collect(),
            interleaving: nebula::live::program_images(interleaving).0.to_vec(),
        }
    }
}

enum Backend {
    Prover(Box<live::TransactionProver>),
    Verifier(Box<live::TransactionVerifier>),
}

impl Backend {
    fn verifier(&self) -> &live::TransactionVerifier {
        match self {
            Self::Prover(p) => p.verifier(),
            Self::Verifier(v) => v,
        }
    }
}

/// Reuse across transactions to amortize circuit compilation and key setup.
pub struct TransactionProver {
    engine: Engine,
    applications: Applications,
    cached: Option<(CircuitSet, Backend)>,
}

impl TransactionProver {
    pub fn new(engine: Engine) -> Self {
        Self {
            engine,
            applications: Applications::default(),
            cached: None,
        }
    }

    fn require_supported_engine(&self) -> wasmtime::Result<()> {
        match self.engine {
            Engine::Optimized => Ok(()),
            Engine::Metal
                if cfg!(all(
                    feature = "metal",
                    target_os = "macos",
                    target_arch = "aarch64"
                )) =>
            {
                Ok(())
            }
            Engine::Metal => bail!("Metal requires the metal feature and an Apple Silicon Mac"),
            Engine::Cuda => bail!("the CUDA engine is not connected to this crate"),
        }
    }

    fn setup(
        &mut self,
        programs: WasmPrograms<'_>,
        interleaving: &nebula::Program,
        proving: bool,
    ) -> wasmtime::Result<(&Backend, bool)> {
        let circuits = CircuitSet::new(&programs, interleaving);
        let reused = self.cached.as_ref().is_some_and(|(key, backend)| {
            key == &circuits && (!proving || matches!(backend, Backend::Prover(_)))
        });
        if !reused {
            self.cached = None;
            let package = package("PGL_LIVE_FPRIME")?;
            let mut templates = Vec::<Run>::new();
            for ((size, _), program) in programs {
                let app = self.applications.wasm(size)?;
                templates.push(application::template(
                    program,
                    app,
                    app.r1cs(),
                    &WasmApplication::columns(),
                )?);
            }
            let wasm = templates.iter().collect::<Vec<_>>();
            let il = self
                .applications
                .interleaving()?
                .template(interleaving)
                .map_err(wasmtime::Error::from_anyhow)?;
            let backend = if proving {
                Backend::Prover(Box::new(live::TransactionProver::load(
                    &package, &wasm, &il,
                )?))
            } else {
                Backend::Verifier(Box::new(live::TransactionVerifier::load(
                    &package, &wasm, &il,
                )?))
            };
            self.cached = Some((circuits, backend));
        }
        Ok((&self.cached.as_ref().expect("loaded circuit set").1, reused))
    }

    /// `execution` must have been decoded from `registry`.
    pub fn prove(
        &mut self,
        registry: &pgl_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
    ) -> wasmtime::Result<(TransactionProof, ProofTimings)> {
        self.require_supported_engine()?;
        let transaction = &execution.transaction;
        let coroutines = coroutine_ids(execution)?;

        let mut instances = Vec::with_capacity(coroutines.len());
        let captured = registry
            .instances()
            .map_err(|error| wasmtime::format_err!("trace capture failed: {error}"))?
            .collect::<Vec<_>>();
        ensure!(
            captured.len() == coroutines.len(),
            "the registry holds {} instances but the execution has {} coroutines",
            captured.len(),
            coroutines.len()
        );
        let methods = method_dictionary(&transaction.trace);

        let mut wasm = Vec::with_capacity(captured.len());
        for ((index, captured), id) in captured.into_iter().zip(coroutines) {
            let input = WasmInput::from_capture(index, captured, &mut self.applications)?;
            let app = self.applications.wasm(input.size)?;
            let coroutine = id.checked_encoded().context("coroutine ID out of range")?;
            let (instance, execution) = input.capture(app, coroutine)?;
            instances.push(instance);
            wasm.push((coroutine, execution));
        }
        let app = self.applications.interleaving()?;
        let (interleaving, roots) = app
            .execution_with_finalized_roots(&transaction.trace, &transaction.statement)
            .map_err(wasmtime::Error::from_anyhow)?;
        if roots != trace_commitments(&instances) || roots.len() != instances.len() {
            return Err(ProvingError::Circuit(
                Unsatisfied::TransactionCommitment.into(),
            ))
            .context("failed to prove the interleaving");
        }
        let started = Instant::now();
        let program = app.program(&methods, &transaction.statement)?;
        let programs = instances
            .iter()
            .map(|instance| {
                (
                    (
                        instance.size,
                        nebula::live::program_images(&instance.program).0,
                    ),
                    &instance.program,
                )
            })
            .collect();
        let (Backend::Prover(prover), circuit_reused) = self.setup(programs, &program, true)?
        else {
            unreachable!()
        };
        let setup = started.elapsed();
        let started = Instant::now();
        let mut run = prover.start();
        run.push(&live::Transaction::new(&wasm, &interleaving))?;
        drop((wasm, interleaving));
        let proving = started.elapsed();
        let started = Instant::now();
        let proof = run.compress()?;
        let timings = ProofTimings {
            instances: instances.len(),
            circuit_reused,
            setup,
            proving,
            compression: started.elapsed(),
        };
        let proof = TransactionProof {
            instances,
            proof,
            methods,
        };
        proof.check_claims(&transaction.statement)?;
        Ok((proof, timings))
    }

    /// Verify against independently prepared programs and the expected statement.
    pub fn verify(
        &mut self,
        proof: &TransactionProof,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<()> {
        self.require_supported_engine()?;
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
            proof
                .instances
                .iter()
                .filter(|instance| matches!(
                    CoroutineId::from_packed(instance.coroutine),
                    Some(CoroutineId::Token(_))
                ))
                .count()
                == token_count,
            "missing or unexpected token instance"
        );

        proof.check_claims(statement)?;
        let mut programs = WasmPrograms::new();
        let mut wasm = Vec::with_capacity(proof.instances.len());
        for instance in &proof.instances {
            let (program, initial) = expected.instance(
                instance.coroutine,
                instance.size,
                &instance.program,
                &instance.initial,
            )?;
            programs.insert(
                (instance.size, nebula::live::program_images(program).0),
                program,
            );
            wasm.push((
                instance.coroutine,
                application::run_start(program, &state_words(*initial))?,
            ));
        }
        let app = self.applications.interleaving()?;
        let program = app.program(&proof.methods, statement)?;
        let start = app
            .start(&program, &proof.methods)
            .map_err(wasmtime::Error::from_anyhow)?;
        let (backend, _) = self.setup(programs, &program, false)?;
        backend
            .verifier()
            .verify(&[live::Statement::new(&wasm, &start)], &proof.proof)
            .context("invalid joint transaction proof")?;
        Ok(())
    }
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

fn trace_commitments(instances: &[WasmInstance]) -> TraceCommitments {
    instances
        .iter()
        .map(|instance| (instance.coroutine, instance.last.comm_chain))
        .collect()
}

#[test]
#[ignore = "requires the trusted F′ package and a release build"]
fn all_wasm_sizes_fit_the_verifier() -> wasmtime::Result<()> {
    let mut applications = Applications::default();
    for size in [
        WasmSize::Micro,
        WasmSize::Small,
        WasmSize::Medium,
        WasmSize::Large,
    ] {
        let geometry = size.geometry();
        let program = nebula::Program::new(
            geometry,
            vec![0; geometry.rom_size()],
            vec![0; geometry.ram_size()],
        )?;
        let app = applications.wasm(size)?;
        let template =
            application::template(&program, app, app.r1cs(), &WasmApplication::columns())?;
        live::TransactionVerifier::load(&package("PGL_LIVE_FPRIME")?, &[], &template)
            .with_context(|| format!("loading {size:?}"))?;
    }
    Ok(())
}
