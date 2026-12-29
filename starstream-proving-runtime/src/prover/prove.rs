//! One compressed argument for the transaction's Wasm runs and interleaving.

#[cfg(all(test, feature = "proof-tests"))]
mod ordered_create;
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

fn lane_package() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../.deps/nightstream/vectors/lane_package")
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

const SCRATCH_BYTES: usize = 128 << 20;

#[derive(Default)]
struct WasmScratch {
    batch: Vec<pgl_application::F>,
    witness: Vec<pgl_application::F>,
}

impl WasmScratch {
    fn reset(&mut self) {
        self.clear_with_limit(SCRATCH_BYTES);
    }

    fn clear_with_limit(&mut self, bytes: usize) {
        let mut remaining = bytes / size_of::<pgl_application::F>();
        for words in [&mut self.batch, &mut self.witness] {
            words.fill(pgl_application::F::default());
            std::hint::black_box(words.as_mut_slice());
            words.clear();
            if words.capacity() > remaining {
                *words = Vec::new();
            }
            remaining -= words.capacity();
        }
    }
}

fn owned_step(
    application: &WasmApplication,
    state: &WasmStepState,
    input: WasmStep,
    memory: &nebula::Memory,
) -> Result<nebula::Transition<WasmStepState>, pgl_wasm::nebula::WasmStepError> {
    use pgl_wasm::nebula::WasmStepError;
    let transition = application
        .r1cs()
        .step_owned(&state_words(*state), input.z, memory)?;
    if transition.next != state_words(input.next) {
        return Err(WasmStepError::Next);
    }
    Ok(nebula::Transition {
        next: input.next,
        ports: transition.ports,
        aux: transition.aux,
    })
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

    fn capture(
        self,
        application: &WasmApplication,
        coroutine: u32,
        scratch: &mut WasmScratch,
    ) -> wasmtime::Result<(WasmInstance, Execution)> {
        let start = application::run_start(&self.program, &state_words(self.initial))?;
        let mut run = nebula::live::Run::new(application.clone(), &self.program, self.initial);
        let mut steps = Vec::new();
        let index = self.index;
        for segment in
            self.size
                .segments_into(&self.trace, &mut scratch.batch, &mut scratch.witness)?
        {
            let inputs =
                segment.map_err(|error| wasmtime::format_err!("instance {index}: {error}"))?;
            steps.extend(run.steps_with(inputs, &mut scratch.witness, owned_step)?);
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

struct NativeExecution {
    instances: Vec<WasmInstance>,
    wasm: Vec<(u32, Execution)>,
    interleaving: Execution,
    methods: Vec<MethodHash>,
}

impl Applications {
    fn capture(
        &mut self,
        registry: &pgl_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
        scratch: &mut WasmScratch,
    ) -> wasmtime::Result<NativeExecution> {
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
            let input = WasmInput::from_capture(index, captured, self)?;
            let app = self.wasm(input.size)?;
            let coroutine = id.checked_encoded().context("coroutine ID out of range")?;
            let result = input.capture(app, coroutine, scratch);
            scratch.reset();
            let (instance, execution) = result?;
            instances.push(instance);
            wasm.push((coroutine, execution));
        }
        let app = self.interleaving()?;
        let (interleaving, roots) = app
            .execution_with_finalized_roots(&transaction.trace, &transaction.statement)
            .map_err(wasmtime::Error::from_anyhow)?;
        if roots != trace_commitments(&instances) || roots.len() != instances.len() {
            return Err(ProvingError::Circuit(
                Unsatisfied::TransactionCommitment.into(),
            ))
            .context("failed to prove the interleaving");
        }
        Ok(NativeExecution {
            instances,
            wasm,
            interleaving,
            methods,
        })
    }

    fn wasm_template(
        &mut self,
        size: WasmSize,
        program: &nebula::Program,
    ) -> wasmtime::Result<Run> {
        let app = self.wasm(size)?;
        Ok(application::template(
            program,
            app,
            app.r1cs(),
            &WasmApplication::columns(),
        )?)
    }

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

#[derive(Default)]
struct WasmTemplates<'a> {
    programs: BTreeMap<(WasmSize, &'a [u32]), &'a nebula::Program>,
}

impl<'a> WasmTemplates<'a> {
    fn register(&mut self, size: WasmSize, program: &'a nebula::Program) {
        let (rom, _) = nebula::live::program_images(program);
        self.programs.insert((size, rom), program);
    }
}

#[derive(PartialEq, Eq)]
struct CircuitSet {
    wasm: Vec<(WasmSize, Vec<u32>)>,
    interleaving: Vec<u32>,
}

impl CircuitSet {
    fn new(templates: &WasmTemplates<'_>, interleaving: &nebula::Program) -> Self {
        Self {
            wasm: templates
                .programs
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
    scratch: WasmScratch,
    cached: Option<(CircuitSet, Backend)>,
}

impl TransactionProver {
    pub fn new(engine: Engine) -> Self {
        Self {
            engine,
            applications: Applications::default(),
            scratch: WasmScratch::default(),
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
        wasm_templates: WasmTemplates<'_>,
        interleaving: &nebula::Program,
        proving: bool,
    ) -> wasmtime::Result<(&Backend, bool)> {
        let circuits = CircuitSet::new(&wasm_templates, interleaving);
        let reused = self.cached.as_ref().is_some_and(|(key, backend)| {
            key == &circuits && (!proving || matches!(backend, Backend::Prover(_)))
        });
        if !reused {
            self.cached = None;
            let package = lane_package();
            let mut templates = Vec::<Run>::new();
            for ((size, _), program) in wasm_templates.programs {
                templates.push(self.applications.wasm_template(size, program)?);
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
        let NativeExecution {
            instances,
            wasm,
            interleaving,
            methods,
        } = self
            .applications
            .capture(registry, execution, &mut self.scratch)?;
        let transaction = &execution.transaction;
        let app = self.applications.interleaving()?;
        let started = Instant::now();
        let program = app.program(&methods, &transaction.statement)?;
        let mut templates = WasmTemplates::default();
        for instance in &instances {
            templates.register(instance.size, &instance.program);
        }
        let (Backend::Prover(prover), circuit_reused) = self.setup(templates, &program, true)?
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
    /// The caller must authenticate the component bytes and the transaction statement.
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
        let mut templates = WasmTemplates::default();
        let mut wasm = Vec::with_capacity(proof.instances.len());
        for instance in &proof.instances {
            let (program, initial) = expected.instance(
                instance.coroutine,
                instance.size,
                &instance.program,
                &instance.initial,
            )?;
            templates.register(instance.size, program);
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
        let (backend, _) = self.setup(templates, &program, false)?;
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
fn shared_templates_keep_distinct_programs_and_starts() -> wasmtime::Result<()> {
    use super::verification::program_id;
    let size = WasmSize::Micro;
    let geometry = size.geometry();
    let program = |rom, ram| {
        nebula::Program::new(
            geometry,
            vec![rom; geometry.rom_size()],
            vec![ram; geometry.ram_size()],
        )
    };
    let a = program(1, 10)?;
    let b = program(1, 20)?;
    let other = program(2, 10)?;
    let mut templates = WasmTemplates::default();
    templates.register(size, &a);
    let key = CircuitSet::new(&templates, &a);
    templates.register(size, &b);
    assert!(key == CircuitSet::new(&templates, &b));
    assert_eq!(templates.programs.len(), 1);
    assert_ne!(program_id(&a), program_id(&b));
    let starts = [&b, &a, &b].map(|p| application::run_start(p, &[0]).unwrap());
    assert_eq!(starts.map(|s| s.ram[0]), [20, 10, 20]);

    assert!(key != CircuitSet::new(&templates, &other));
    templates.register(size, &other);
    assert!(key != CircuitSet::new(&templates, &a));
    assert_eq!(templates.programs.len(), 2);
    Ok(())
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
        live::TransactionVerifier::load(&lane_package(), &[], &template)
            .with_context(|| format!("loading {size:?}"))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scratch_charges_capacity_and_discards_oversized_storage() {
        let mut lane = WasmScratch {
            batch: Vec::with_capacity(30),
            witness: Vec::with_capacity(20),
        };
        lane.batch.push(Default::default());
        lane.witness.push(Default::default());
        let bytes = size_of::<pgl_application::F>();
        lane.clear_with_limit(40 * bytes);
        assert_eq!(lane.batch.capacity(), 30);
        assert_eq!(lane.witness.capacity(), 0);
        assert!(lane.batch.is_empty());
        lane.clear_with_limit(10 * bytes);
        assert_eq!(lane.batch.capacity(), 0);
    }
}
