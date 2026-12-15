use std::time::{Duration, Instant};

use minicbor::{Decode, Encode};
use pgl_application::nebula::{Program, live as capture};
use pgl_starstream::{
    Fq, Run,
    live::{RunFold, RunProof, RunProver, RunVerifier},
};
use pgl_wasm::WasmStepState;
use pgl_wasm::nebula::{WasmApplication, WasmSize, WasmStep, state_words};
use protogalattice::Cpu;
use starstream_interleaving_prover::proving::capture_inputs;
use wasmtime::error::Context as _;
use wasmtime::{Result, ensure};

fn error(e: impl std::fmt::Debug) -> wasmtime::Error {
    wasmtime::format_err!("{e:?}")
}

fn canonical_state(state: WasmStepState) -> Result<Vec<Fq>> {
    state_words(state)
        .into_iter()
        .map(|word| Fq::from_canonical(word).context("noncanonical WASM state"))
        .collect()
}

/// Compressed argument for a single WASM instance and its final RAM commitment.
#[derive(Encode, Decode)]
pub struct WasmProof {
    #[n(0)]
    steps: u32,
    #[n(1)]
    ram_commitment: [u64; 4],
    #[cbor(n(2), with = "minicbor::bytes")]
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

fn template(size: WasmSize, application: &WasmApplication, program: &Program) -> Result<Run> {
    let geometry = size.geometry();
    let circuit = capture::circuit(
        &geometry,
        application,
        application.r1cs(),
        &WasmApplication::columns(),
    )?;
    capture_inputs::template(&geometry, circuit, capture::program_images(program).0)
        .map_err(wasmtime::Error::from_anyhow)
}

pub(super) fn verifier(size: WasmSize, program: &Program) -> Result<RunVerifier> {
    RunVerifier::load(
        &super::package("PGL_LIVE_FPRIME")?,
        &template(size, &size.application()?, program)?,
    )
    .map_err(error)
}

pub(super) fn verify(
    verifier: &RunVerifier,
    size: WasmSize,
    program: &Program,
    initial: WasmStepState,
    last: WasmStepState,
    proof: &WasmProof,
) -> Result<()> {
    let start = capture_inputs::run_start(size.geometry(), program, state_words(initial))
        .map_err(wasmtime::Error::from_anyhow)?;
    let field = |word| Fq::from_canonical(word).context("noncanonical WASM RAM commitment");
    let [a, b, c, d] = proof.ram_commitment;
    verifier
        .verify(
            &start,
            &RunProof {
                steps: proof.steps,
                final_state: canonical_state(last)?,
                ram_commitment: [field(a)?, field(b)?, field(c)?, field(d)?],
                bytes: proof.argument.clone(),
            },
        )
        .map_err(error)
}

/// A reusable prover bound to a named WASM size and a program ROM.
pub struct WasmProofContext {
    pub(super) application: WasmApplication,
    pub(super) prover: RunProver,
    size: WasmSize,
    template: Run,
}

pub(super) struct FoldedWasm<'a> {
    fold: RunFold<'a>,
    last: Vec<Fq>,
    pub(super) proving: Duration,
    pub(super) preparation: Duration,
}

impl FoldedWasm<'_> {
    pub(super) fn compress(self) -> Result<WasmProof> {
        let proof = self.fold.compress(&self.last).map_err(error)?;
        Ok(WasmProof {
            steps: proof.steps,
            ram_commitment: proof.ram_commitment.map(Fq::get),
            argument: proof.bytes,
        })
    }
}

impl WasmProofContext {
    /// Load the trusted F′ package. Requiring Metal fails if the backend is unavailable.
    pub fn new(size: WasmSize, program: &Program, metal: bool) -> Result<Self> {
        Self::load(size, program, metal, None)
    }

    pub(super) fn load(
        size: WasmSize,
        program: &Program,
        metal: bool,
        shared: Option<&RunProver>,
    ) -> Result<Self> {
        let application = size.application()?;
        let mut template = template(size, &application, program)?;
        let prover = RunProver::load(
            &super::package("PGL_LIVE_FPRIME")?,
            &template,
            metal,
            shared,
        )
        .map_err(error)?;
        template.rows = Vec::new();
        template.declared_boolean = Vec::new();
        Ok(Self {
            application,
            prover,
            size,
            template,
        })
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
        run.compress()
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
        let geometry = self.size.geometry();
        let start = capture_inputs::run_start(geometry, program, state_words(initial))
            .map_err(wasmtime::Error::from_anyhow)?;
        let mut fold = self.prover.start(cpu, &start).map_err(error)?;
        let mut segment = self.template.clone();
        let mut proving = started.elapsed();
        let mut preparation = Duration::ZERO;
        let mut segments = segments.into_iter();
        loop {
            let started = Instant::now();
            let Some(part) = segments.next() else { break };
            let part = part?;
            preparation += started.elapsed();
            let started = Instant::now();
            capture_inputs::fill(&mut segment, captured.steps(&part)?);
            fold.push(&segment).map_err(error)?;
            proving += started.elapsed();
        }
        Ok(FoldedWasm {
            fold,
            last: canonical_state(last)?,
            proving,
            preparation,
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
        verify(
            self.prover.verifier(),
            self.size,
            program,
            initial,
            last,
            proof,
        )
    }
}

#[test]
#[ignore = "requires the trusted F′ package and a release build"]
fn all_wasm_sizes_fit_the_verifier() -> Result<()> {
    for size in [
        WasmSize::Micro,
        WasmSize::Small,
        WasmSize::Medium,
        WasmSize::Large,
    ] {
        let geometry = size.geometry();
        let program = Program::new(
            geometry,
            vec![0; geometry.rom_size()],
            vec![0; geometry.ram_size()],
        )?;
        verifier(size, &program).with_context(|| format!("loading {size:?}"))?;
    }
    Ok(())
}
