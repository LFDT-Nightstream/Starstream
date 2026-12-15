mod packages;

use std::time::{Duration, Instant};

use minicbor::{Decode, Encode};
use pgl_application::nebula::{Program, live as capture};
use pgl_runs::{Block, Fq, Segment};
use pgl_wasm::WasmStepState;
use pgl_wasm::nebula::{WasmApplication, WasmSize, WasmStep, state_words};
use protogalattice::{
    Cpu, HonestRun, LaneAssembly, LaneIvc, LaneIvcKey, LaneSetup, MemoryClaim, RunStatement,
    Secret, claim_checks,
    compress::{ProverKey, VerificationKey},
    compress_lane_ivc, state_digest, verify_lane_ivc_compressed,
};
use starstream_interleaving_prover::proving::capture_inputs;
use wasmtime::error::Context as _;
use wasmtime::{Result, ensure};

const SEED: [u8; 32] = [
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25,
    26, 27, 28, 29, 30, 31,
];

fn error(e: impl std::fmt::Debug) -> wasmtime::Error {
    wasmtime::format_err!("{e:?}")
}

fn canonical_state(state: WasmStepState) -> Result<Vec<Fq>> {
    state_words(state)
        .into_iter()
        .map(|word| Fq::from_canonical(word).context("noncanonical WASM state"))
        .collect()
}

/// Compressed argument for a single WASM instance and its public memory carry.
#[derive(Encode, Decode)]
pub struct WasmProof {
    #[n(0)]
    steps: u32,
    #[n(1)]
    segments: u64,
    #[n(2)]
    final_words: [u64; 42],
    #[cbor(n(3), with = "minicbor::bytes")]
    argument: Vec<u8>,
}

impl WasmProof {
    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        Ok(minicbor::to_vec(self)?)
    }

    pub fn from_bytes(bytes: &[u8]) -> Result<Self> {
        let mut decoder = minicbor::Decoder::new(bytes);
        let proof = decoder.decode()?;
        ensure!(
            decoder.position() == bytes.len(),
            "trailing bytes in WASM proof"
        );
        Ok(proof)
    }
}

struct Circuit {
    size: WasmSize,
    application: WasmApplication,
    template: Segment,
    block: Block,
    assembly: LaneAssembly,
    steps_per_block: usize,
}

impl Circuit {
    fn load(size: WasmSize) -> Result<Self> {
        let application = size.application()?;
        let geometry = size.geometry();
        let circuit = capture::circuit(
            &geometry,
            &application,
            application.r1cs(),
            &WasmApplication::columns(),
        )?;
        let mut template =
            capture_inputs::template(&geometry, circuit).map_err(wasmtime::Error::from_anyhow)?;
        let (name, setting) = match size {
            WasmSize::Micro => ("micro", "PGL_LIVE_MICRO"),
            WasmSize::Small => ("small", "PGL_LIVE_SMALL"),
            WasmSize::Medium => ("medium", "PGL_LIVE_MEDIUM"),
            WasmSize::Large => ("large", "PGL_LIVE_LARGE"),
        };
        let (memory, steps_per_block) =
            packages::memory(&super::package(setting)?, name, &template)?;
        let block = Block::new(&template).map_err(error)?;
        let joined = block.join(memory, steps_per_block).map_err(error)?;
        let spans = joined.spans(block.spans());
        let assembly = LaneAssembly::new(
            packages::fprime(&super::package("PGL_LIVE_FPRIME")?)?,
            joined,
            &spans,
        )
        .map_err(error)?;
        template.rows = vec![];
        template.declared_boolean = vec![];
        Ok(Self {
            size,
            application,
            template,
            block,
            assembly,
            steps_per_block,
        })
    }
}

pub(super) struct WasmVerifier {
    size: WasmSize,
    n: usize,
    key: LaneIvcKey,
    compression: VerificationKey,
}

impl WasmVerifier {
    pub(super) fn new(size: WasmSize) -> Result<Self> {
        let circuit = Circuit::load(size)?;
        Self::from_assembly(circuit.size, circuit.steps_per_block, circuit.assembly)
    }

    fn from_assembly(size: WasmSize, n: usize, assembly: LaneAssembly) -> Result<Self> {
        let key = LaneIvcKey::new(assembly, SEED);
        let compression = VerificationKey::new(&SEED, key.lane_key().shape().m()).map_err(error)?;
        Ok(Self {
            size,
            n,
            key,
            compression,
        })
    }

    pub(super) fn verify(
        &self,
        program: &Program,
        initial: WasmStepState,
        last: WasmStepState,
        proof: &WasmProof,
    ) -> Result<()> {
        let start = capture_inputs::run_start(self.size.geometry(), program, state_words(initial))
            .map_err(wasmtime::Error::from_anyhow)?;
        let final_state = canonical_state(last)?;
        let mut carry = [Fq::ZERO; 42];
        for (dst, &word) in carry.iter_mut().zip(&proof.final_words) {
            *dst = Fq::from_canonical(word).context("noncanonical WASM memory carry")?;
        }
        let claim = MemoryClaim {
            initial: &start.initial,
            final_state: &final_state,
            final_words: &carry,
            segments: proof.segments,
            final_ts: carry[2].get(),
            final_root: [carry[38], carry[39], carry[40], carry[41]],
        };
        let z0 = state_digest(&start.initial, &start.plan.start_words());
        let zn = state_digest(&final_state, &carry);
        claim_checks(
            &start.plan,
            self.n,
            u64::from(proof.steps),
            &z0,
            &zn,
            &claim,
        )
        .map_err(error)?;
        let statement = RunStatement {
            key: &self.key,
            steps: proof.steps,
            z0: &z0,
            zn: &zn,
        };
        verify_lane_ivc_compressed(&self.compression, &[statement], &proof.argument).map_err(error)
    }
}

/// Reusable prover for one named WASM circuit. It loads the trusted F′ and memory packages
/// from `PGL_LIVE_FPRIME` and the corresponding `PGL_LIVE_MICRO/SMALL/MEDIUM/LARGE` directory.
pub struct WasmProofContext {
    pub(super) application: WasmApplication,
    pub(super) verifier: WasmVerifier,
    template: Segment,
    block: Block,
    assembly: LaneAssembly,
    setup: LaneSetup,
    compression: ProverKey,
}

pub(super) struct FoldedWasm<'a> {
    ivc: LaneIvc<'a>,
    segments: u64,
    final_words: [u64; 42],
    pub(super) proving: Duration,
    pub(super) preparation: Duration,
}

impl WasmProofContext {
    pub fn new(size: WasmSize) -> Result<Self> {
        let circuit = Circuit::load(size)?;
        let mut assembly = circuit.assembly.clone_for_execution();
        let verifier =
            WasmVerifier::from_assembly(size, circuit.steps_per_block, circuit.assembly)?;
        let mut setup = verifier.key.prover_setup();
        assembly.share_execution_rows(&setup);
        let (compression, shared) =
            ProverKey::deferred_pinned(&SEED, verifier.compression.blocks()).map_err(error)?;
        ensure!(
            setup.share_commitment_key(&shared),
            "WASM commitment key differs from the compression key"
        );
        Ok(Self {
            application: circuit.application,
            verifier,
            template: circuit.template,
            block: circuit.block,
            assembly,
            setup,
            compression,
        })
    }

    /// Require Metal for every compressed proof produced by this context.
    pub fn require_metal(&mut self) -> Result<()> {
        self.compression.require_metal().map_err(error)
    }

    /// Prove this complete instance, in segment order, from the supplied program and endpoints.
    pub fn prove(
        &self,
        program: &Program,
        initial: WasmStepState,
        last: WasmStepState,
        segments: impl IntoIterator<Item = Result<Vec<WasmStep>>>,
    ) -> Result<WasmProof> {
        let cpu = Cpu::default().with_threads(rayon::current_num_threads());
        let run = self.fold(&cpu, program, initial, last, segments)?;
        self.compress(&run)
    }

    pub(super) fn fold<'a>(
        &'a self,
        cpu: &'a Cpu,
        program: &Program,
        initial: WasmStepState,
        last: WasmStepState,
        segments: impl IntoIterator<Item = Result<Vec<WasmStep>>>,
    ) -> Result<FoldedWasm<'a>> {
        let started = Instant::now();
        let mut captured = capture::Run::new(self.application.clone(), program, initial);
        let geometry = self.verifier.size.geometry();
        let start = capture_inputs::run_start(geometry, program, state_words(initial))
            .map_err(wasmtime::Error::from_anyhow)?;
        let (mut memory, z0) =
            HonestRun::<Secret<Fq>>::start_with_state(&start.plan, &start.initial);
        let mut ivc = LaneIvc::start(&self.assembly, &self.setup, cpu, &z0).map_err(error)?;
        let n = self.verifier.n;
        let mut proving = started.elapsed();
        let mut preparation = Duration::ZERO;
        let mut segments = segments.into_iter();
        loop {
            let started = Instant::now();
            let Some(part) = segments.next() else { break };
            let part = part?;
            preparation += started.elapsed();
            let started = Instant::now();
            let mut segment = self.template.clone();
            (segment.steps, segment.trace) = captured
                .segment(&part)?
                .into_iter()
                .map(capture_inputs::step_witness)
                .unzip();
            let words = segment.memory_words(&mut memory, n).map_err(error)?;
            for (i, block) in words.iter().enumerate() {
                let inputs = self
                    .block
                    .private_inputs(&segment, i * n..(i + 1) * n, block);
                ivc.step(&inputs).map_err(error)?;
            }
            proving += started.elapsed();
        }
        let started = Instant::now();
        let carry = memory.final_words();
        let final_state = canonical_state(last)?;
        ensure!(
            ivc.state() == state_digest(&final_state, &carry),
            "WASM run did not reach its expected final state"
        );
        Ok(FoldedWasm {
            ivc,
            segments: captured.statement().segments,
            final_words: carry.map(Fq::get),
            proving: proving + started.elapsed(),
            preparation,
        })
    }

    pub(super) fn compress(&self, run: &FoldedWasm<'_>) -> Result<WasmProof> {
        let argument = compress_lane_ivc(&self.compression, &[(&self.verifier.key, &run.ivc)])
            .map_err(error)?
            .to_bytes();
        Ok(WasmProof {
            steps: run.ivc.steps(),
            segments: run.segments,
            final_words: run.final_words,
            argument,
        })
    }

    /// Check this instance's proof against the caller's authenticated program and expected states.
    pub fn verify(
        &self,
        program: &Program,
        initial: WasmStepState,
        last: WasmStepState,
        proof: &WasmProof,
    ) -> Result<()> {
        self.verifier.verify(program, initial, last, proof)
    }
}
