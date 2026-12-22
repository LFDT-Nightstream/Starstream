//! One compressed argument for every Wasm instance of a transaction and its interleaving.
//!
//! [`TransactionProver`] proves the same runs independently. The two proofs have different types,
//! encodings and boundary digests, and neither verifier accepts the other's argument. A joint
//! proof opens the final RAM of every run.

mod wire;
pub use wire::EncodedJointTransactionProof;

use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

use pgl_application::nebula::Program;
use pgl_starstream::Run;
use pgl_starstream::live::application::{Execution, canonical_state, run_start};
use pgl_starstream::live::{CreateCircuits, CreateContext, CreateVerifier, LiveError, RunClaim};
use pgl_wasm::nebula::{WasmApplication, state_words};
use starstream_interleaving_prover::proving::LiveInterleaving;

use super::*;

/// The public claim of one core Wasm instance in a joint proof.
pub struct JointWasmInstance {
    /// The packed coroutine id whose trace commitment this instance proves.
    pub coroutine: u32,
    pub size: WasmSize,
    program: Program,
    initial: WasmStepState,
    last: WasmStepState,
    steps: u32,
    final_ram: Vec<u32>,
}

/// A transaction proof with one argument. [`JointTransactionProver::verify`] checks it.
pub struct JointTransactionProof {
    pub instances: Vec<JointWasmInstance>,
    methods: Vec<MethodHash>,
    interleaving: RunClaim,
    argument: Vec<u8>,
}

#[derive(Clone, Copy, Debug)]
pub struct JointProofTimings {
    pub circuits_reused: bool,
    /// `proving` folds every run and `compression` proves the final argument.
    pub phases: ProofPhaseTimings,
}

/// The circuits of one argument. Nightstream pads them to a common width, so a proof verifies only
/// under the exact set it was proved with.
#[derive(Eq, PartialEq)]
struct Circuits {
    wasm: BTreeSet<CircuitId>,
    interleaving_rom: Vec<u32>,
}

/// Reuse across transactions with the same programs and method dictionary to amortize setup.
#[derive(Default)]
pub struct JointTransactionProver {
    engine: Engine,
    applications: BTreeMap<WasmSize, WasmApplication>,
    interleaving: Option<LiveInterleaving>,
    prover: Option<(Circuits, CreateContext)>,
    verifier: Option<(Circuits, CreateVerifier)>,
}

impl WasmInput {
    fn execute(&self, application: &WasmApplication) -> wasmtime::Result<Execution> {
        let mut run = nebula::live::Run::new(application.clone(), &self.program, self.initial);
        let mut steps = Vec::new();
        for segment in self.segments()? {
            steps.extend(run.steps(&segment?)?);
        }
        Ok(Execution {
            start: run_start(&self.program, &state_words(self.initial))?,
            steps,
        })
    }
}

impl JointTransactionProver {
    pub fn new(engine: Engine) -> Self {
        Self {
            engine,
            ..Self::default()
        }
    }

    fn application(&mut self, size: WasmSize) -> wasmtime::Result<&WasmApplication> {
        Ok(match self.applications.entry(size) {
            std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::btree_map::Entry::Vacant(entry) => entry.insert(size.application()?),
        })
    }

    fn interleaving(&mut self) -> wasmtime::Result<&LiveInterleaving> {
        if self.interleaving.is_none() {
            let config = ProofConfig::for_limits(Limits::SMALL_DEFAULTS, BATCH_SIZE)?;
            self.interleaving = Some(LiveInterleaving::new(config)?);
        }
        Ok(self.interleaving.as_ref().expect("initialized above"))
    }

    fn load<T>(
        &mut self,
        programs: &BTreeMap<CircuitId, &Program>,
        methods: &[MethodHash],
        statement: &TransactionStatement,
        load: impl FnOnce(&Path, &[&Run], &Run) -> Result<T, LiveError>,
    ) -> wasmtime::Result<T> {
        let wasm = programs
            .iter()
            .map(|((size, _), program)| wasm::template(self.application(*size)?, program))
            .collect::<wasmtime::Result<Vec<_>>>()?;
        let interleaving = self
            .interleaving()?
            .template(methods, statement)
            .map_err(wasmtime::Error::from_anyhow)?;
        Ok(load(
            &package("PGL_LIVE_FPRIME")?,
            &wasm.iter().collect::<Vec<_>>(),
            &interleaving,
        )?)
    }

    /// `execution` must have been decoded from `registry`, and all of it must be public. Returns an
    /// error before folding if the runs, the interleaving included, exceed one argument's capacity:
    /// 32 runs of one step, or 31 when up to 8 runs take several steps and count twice.
    /// [`TransactionProver`] has no such limit.
    pub fn prove(
        &mut self,
        registry: &pgl_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
    ) -> wasmtime::Result<(JointTransactionProof, JointProofTimings)> {
        self.engine.require_supported()?;
        let InterleavedTransaction {
            trace, statement, ..
        } = &execution.transaction;
        let mut inputs = Vec::new();
        let mut executions = Vec::new();
        for ((index, captured), coroutine) in captured_instances(registry, execution)? {
            let input =
                WasmInput::from_capture(index, captured, |size| self.applications.get(&size))?;
            executions.push(input.execute(self.application(input.size)?)?);
            inputs.push((coroutine.encoded(), input));
        }
        let roots = inputs
            .iter()
            .map(|(coroutine, input)| (*coroutine, input.last.comm_chain))
            .collect();
        let interleaving = self
            .interleaving()?
            .execute(trace, statement, &roots)
            .map_err(wasmtime::Error::from_anyhow)
            .context("failed to execute the interleaving")?;
        let methods = method_dictionary(trace);
        let programs = inputs
            .iter()
            .map(|(_, input)| (circuit_id(input.size, &input.program), &input.program))
            .collect();
        let circuits = Circuits::new(&programs, &interleaving.start.rom);
        let started = Instant::now();
        let circuits_reused = self
            .prover
            .as_ref()
            .is_some_and(|(loaded, _)| *loaded == circuits);
        if !circuits_reused {
            self.prover = None;
            let options = self.engine.options();
            let context =
                self.load(&programs, &methods, statement, |package, wasm, template| {
                    CreateCircuits::load(package, wasm, template)?.into_prover_with(options)
                })?;
            self.prover = Some((circuits, context));
        }
        let (_, context) = self.prover.as_ref().expect("loaded above");
        let setup = started.elapsed();
        let started = Instant::now();
        let mut proof = context
            .prove_executions(executions, interleaving)
            .context("failed to prove the transaction in one argument")?;
        let compression = proof.timings.joint;
        let timings = JointProofTimings {
            circuits_reused,
            phases: ProofPhaseTimings {
                setup,
                proving: started.elapsed().saturating_sub(compression),
                compression,
            },
        };
        let interleaving = proof.runs.pop().context("missing interleaving claim")?;
        let instances = inputs
            .into_iter()
            .zip(proof.runs)
            .map(|((coroutine, input), claim)| {
                ensure!(
                    claim.final_state == canonical_state(&state_words(input.last))?,
                    "instance {} was proved to another final state",
                    input.index
                );
                Ok(JointWasmInstance {
                    coroutine,
                    size: input.size,
                    program: input.program,
                    initial: input.initial,
                    last: input.last,
                    steps: claim.steps,
                    final_ram: claim.final_ram,
                })
            })
            .collect::<wasmtime::Result<_>>()?;
        let proof = JointTransactionProof {
            instances,
            methods,
            interleaving,
            argument: proof.joint,
        };
        Ok((proof, timings))
    }

    /// Verify against independently prepared programs and the expected statement.
    pub fn verify(
        &mut self,
        proof: &JointTransactionProof,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<()> {
        check_resource_programs(
            expected,
            statement,
            proof.instances.iter().map(|instance| instance.coroutine),
        )?;
        let mut programs = BTreeMap::new();
        let mut roots = TraceCommitments::new();
        let mut starts = Vec::with_capacity(proof.instances.len());
        let mut claims = Vec::with_capacity(proof.instances.len() + 1);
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
            ensure!(
                roots
                    .insert(instance.coroutine, instance.last.comm_chain)
                    .is_none(),
                "two instances claim the same coroutine"
            );
            programs.insert(circuit_id(instance.size, program), program);
            starts.push(run_start(program, &state_words(*initial))?);
            claims.push(RunClaim {
                steps: instance.steps,
                final_state: canonical_state(&state_words(instance.last))?,
                final_ram: instance.final_ram.clone(),
            });
        }
        claims.push(proof.interleaving.clone());
        let interleaving = self.interleaving()?;
        interleaving
            .check_transaction(&proof.interleaving.final_state, statement, &roots)
            .map_err(wasmtime::Error::from_anyhow)
            .context("the interleaving does not finish the expected transaction")?;
        let start = interleaving
            .start(&proof.methods, statement)
            .map_err(wasmtime::Error::from_anyhow)?;

        let circuits = Circuits::new(&programs, &start.rom);
        let proved = self
            .prover
            .as_ref()
            .filter(|(loaded, _)| *loaded == circuits);
        let verifier = if let Some((_, context)) = proved {
            context.verifier()
        } else {
            if self
                .verifier
                .as_ref()
                .is_none_or(|(loaded, _)| *loaded != circuits)
            {
                self.verifier = None;
                let verifier = self.load(
                    &programs,
                    &proof.methods,
                    statement,
                    CreateVerifier::load_sizes,
                )?;
                self.verifier = Some((circuits, verifier));
            }
            &self.verifier.as_ref().expect("loaded above").1
        };
        verifier
            .verify_executions(&starts, &start, &claims, &proof.argument)
            .context("the joint proof is invalid")
    }
}

impl Circuits {
    fn new(programs: &BTreeMap<CircuitId, &Program>, interleaving_rom: &[u32]) -> Self {
        Self {
            wasm: programs.keys().cloned().collect(),
            interleaving_rom: interleaving_rom.to_vec(),
        }
    }
}
