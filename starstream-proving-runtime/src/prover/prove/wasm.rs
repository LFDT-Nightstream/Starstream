use std::time::{Duration, Instant};

use minicbor::{Decode, Encode};
use pgl_application::nebula::{Program, live as capture};
use pgl_starstream::{
    Fq, Run,
    live::{
        ProverOptions, RunFold, RunProof, RunProver, RunVerifier,
        application::{self, canonical_state, run_start},
    },
};
use pgl_wasm::WasmStepState;
use pgl_wasm::nebula::{WasmApplication, WasmSize, WasmStep, state_words};
use protogalattice::Cpu;
use wasmtime::error::Context as _;
use wasmtime::{Result, ensure};

fn error(e: impl std::fmt::Debug) -> wasmtime::Error {
    wasmtime::format_err!("{e:?}")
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

pub(super) fn template(application: &WasmApplication, program: &Program) -> Result<Run> {
    application::template(
        program,
        application,
        application.r1cs(),
        &WasmApplication::columns(),
    )
    .map_err(error)
}

pub(super) fn verifier(size: WasmSize, program: &Program) -> Result<RunVerifier> {
    RunVerifier::load(
        &super::package("PGL_LIVE_FPRIME")?,
        &template(&size.application()?, program)?,
    )
    .map_err(error)
}

pub(super) fn verify(
    verifier: &RunVerifier,
    program: &Program,
    initial: WasmStepState,
    last: WasmStepState,
    proof: &WasmProof,
) -> Result<()> {
    let start = run_start(program, &state_words(initial)).map_err(error)?;
    let field = |word| Fq::from_canonical(word).context("noncanonical WASM RAM commitment");
    let [a, b, c, d] = proof.ram_commitment;
    verifier
        .verify(
            &start,
            &RunProof {
                steps: proof.steps,
                final_state: canonical_state(&state_words(last)).map_err(error)?,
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
    /// Load the trusted F′ package. `Metal::Required` fails if the backend is unavailable.
    pub fn new(size: WasmSize, program: &Program, options: ProverOptions) -> Result<Self> {
        Self::load(size, program, options, None)
    }

    pub(super) fn load(
        size: WasmSize,
        program: &Program,
        options: ProverOptions,
        shared: Option<&RunProver>,
    ) -> Result<Self> {
        let application = size.application()?;
        let prover = RunProver::load(
            &super::package("PGL_LIVE_FPRIME")?,
            &template(&application, program)?,
            options,
            shared,
        )
        .map_err(error)?;
        Ok(Self {
            application,
            prover,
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
        let start = run_start(program, &state_words(initial)).map_err(error)?;
        let mut fold = self.prover.start(cpu, &start).map_err(error)?;
        let mut proving = started.elapsed();
        let mut preparation = Duration::ZERO;
        let mut segments = segments.into_iter();
        loop {
            let started = Instant::now();
            let Some(part) = segments.next() else { break };
            let part = part?;
            preparation += started.elapsed();
            let started = Instant::now();
            fold.push_steps(&captured.steps(&part)?).map_err(error)?;
            proving += started.elapsed();
        }
        Ok(FoldedWasm {
            fold,
            last: canonical_state(&state_words(last)).map_err(error)?,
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
        verify(self.prover.verifier(), program, initial, last, proof)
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
