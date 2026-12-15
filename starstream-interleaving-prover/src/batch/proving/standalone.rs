//! Compressed proofs of the interleaving alone. The caller must bind the expected
//! coroutine roots to its independently verified WASM executions.
use std::{path::Path, time::Duration};

use super::{
    LiveInterleaving, PreparedInterleaving, ProofConfig, capture_inputs, check_final_state,
};
use anyhow::{Result, ensure};
use minicbor::{Decode, Encode};
use pgl_starstream::{
    Fq, Run,
    live::{RunProof, RunProver, RunVerifier},
};
use protogalattice::Cpu;

use crate::{TraceCommitments, terminal::TerminalClaim, transaction_commitment};
use starstream_interleaving_spec::{MethodHash, Trace, TransactionStatement};

/// A single interleaving claim and its compressed argument, transferable to another verifier.
#[derive(Encode, Decode)]
pub struct CompressedInterleavingProof {
    #[n(0)]
    pub(super) steps: u32,
    #[n(1)]
    pub(super) final_state: Vec<u64>,
    #[n(2)]
    pub(super) ram_commitment: [u64; 4],
    #[cbor(n(3), with = "minicbor::bytes")]
    proof: Vec<u8>,
}

impl CompressedInterleavingProof {
    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        Ok(minicbor::to_vec(self)?)
    }

    pub fn from_bytes(bytes: &[u8]) -> Result<Self> {
        let mut decoder = minicbor::Decoder::new(bytes);
        let proof = decoder.decode()?;
        ensure!(
            decoder.position() == bytes.len(),
            "trailing interleaving proof bytes"
        );
        Ok(proof)
    }
}

impl LiveInterleaving {
    fn template(&self, methods: &[MethodHash], statement: &TransactionStatement) -> Result<Run> {
        let program = self.program(methods, statement)?;
        let (rom, _) = pgl_application::nebula::live::program_images(&program);
        capture_inputs::template(&self.geometry(), self.circuit()?, rom)
    }

    fn matches(
        &self,
        rom: &[u32],
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<bool> {
        let program = self.program(methods, statement)?;
        Ok(pgl_application::nebula::live::program_images(&program).0 == rom)
    }
}

/// Proves interleavings for one program ROM and circuit configuration.
pub struct InterleavingProver {
    application: LiveInterleaving,
    template: Run,
    context: RunProver,
}

impl InterleavingProver {
    pub fn new(
        config: ProofConfig,
        fprime: &Path,
        methods: &[MethodHash],
        statement: &TransactionStatement,
        metal: bool,
    ) -> Result<Self> {
        let application = LiveInterleaving::new(config)?;
        let mut template = application.template(methods, statement)?;
        let context = RunProver::load(fprime, &template, metal, None)?;
        template.rows = Vec::new();
        template.declared_boolean = Vec::new();
        Ok(Self {
            application,
            template,
            context,
        })
    }

    pub fn matches(
        &self,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<bool> {
        self.application
            .matches(&self.template.rom, methods, statement)
    }

    /// Verify against independently supplied methods, statement and coroutine roots
    /// using the verifier already loaded with this prover.
    pub fn verify(
        &self,
        methods: &[MethodHash],
        proof: &CompressedInterleavingProof,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        self.application
            .verify(self.context.verifier(), methods, proof, statement, roots)
    }

    /// Prove a finished transaction trace against the caller's expected roots.
    pub fn prove(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<CompressedInterleavingProof> {
        Ok(self.prove_timed(trace, statement, roots)?.0)
    }

    /// Prove the trace and report how long the backend spent compressing its argument.
    pub fn prove_timed(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<(CompressedInterleavingProof, Duration)> {
        self.prove_prepared(self.application.prepare(trace, statement, roots)?)
    }

    /// Return the proof, roots from the checked finalization rows, and compression time.
    pub fn prove_with_finalized_roots(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
    ) -> Result<(CompressedInterleavingProof, TraceCommitments, Duration)> {
        let (prepared, roots) = self
            .application
            .prepare_with_finalized_roots(trace, statement)?;
        let (proof, compression) = self.prove_prepared(prepared)?;
        Ok((proof, roots, compression))
    }

    fn prove_prepared(
        &self,
        (program, packed, initial): PreparedInterleaving,
    ) -> Result<(CompressedInterleavingProof, Duration)> {
        let geometry = self.application.geometry();
        let mut run = pgl_application::nebula::live::Run::new(
            self.application.app.clone(),
            &program,
            initial.clone(),
        );
        let start = capture_inputs::run_start(geometry, &program, initial)?;
        let cpu = Cpu::default();
        let mut fold = self.context.start(&cpu, &start)?;
        let mut part = self.template.clone();
        let batch = &self.application.batch;
        for rows in packed.rows.chunks(geometry.n * batch.size) {
            capture_inputs::fill(&mut part, run.steps(&super::step_inputs(batch, rows)?)?);
            fold.push(&part)?;
        }
        let last = part.steps.last().ok_or(super::ProvingError::EmptyTrace)?;
        let final_state = &last[part.app_out.start as usize..part.app_out.end as usize];
        let started = std::time::Instant::now();
        let proof = fold.compress(final_state)?;
        Ok((
            CompressedInterleavingProof {
                steps: proof.steps,
                final_state: proof.final_state.into_iter().map(Fq::get).collect(),
                ram_commitment: proof.ram_commitment.map(Fq::get),
                proof: proof.bytes,
            },
            started.elapsed(),
        ))
    }
}

/// Verifier built from the expected circuit, trusted F′ package and program ROM.
pub struct InterleavingVerifier {
    application: LiveInterleaving,
    verifier: RunVerifier,
    rom: Vec<u32>,
}

impl InterleavingVerifier {
    pub fn new(
        config: ProofConfig,
        fprime: &Path,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<Self> {
        let application = LiveInterleaving::new(config)?;
        let template = application.template(methods, statement)?;
        let verifier = RunVerifier::load(fprime, &template)?;
        Ok(Self {
            application,
            verifier,
            rom: template.rom,
        })
    }

    pub fn matches(
        &self,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<bool> {
        self.application.matches(&self.rom, methods, statement)
    }

    /// Supply the independently expected method dictionary, transaction statement, and
    /// coroutine roots. Verification binds all three to a finished interleaving.
    pub fn verify(
        &self,
        methods: &[MethodHash],
        proof: &CompressedInterleavingProof,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        self.application
            .verify(&self.verifier, methods, proof, statement, roots)
    }
}

impl LiveInterleaving {
    fn verify(
        &self,
        verifier: &RunVerifier,
        methods: &[MethodHash],
        proof: &CompressedInterleavingProof,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        let program = self.program(methods, statement)?;
        let start =
            capture_inputs::run_start(self.geometry(), &program, self.initial_words(methods))?;
        let field = |word| {
            Fq::from_canonical(word)
                .ok_or_else(|| anyhow::anyhow!("noncanonical interleaving field word"))
        };
        let [a, b, c, d] = proof.ram_commitment;
        let proof = RunProof {
            steps: proof.steps,
            final_state: proof
                .final_state
                .iter()
                .copied()
                .map(field)
                .collect::<Result<_>>()?,
            ram_commitment: [field(a)?, field(b)?, field(c)?, field(d)?],
            bytes: proof.proof.clone(),
        };
        verifier.verify(&start, &proof)?;
        let state = &proof.final_state;
        let commitment = transaction_commitment(statement, roots)?.map(Fq::reduce);
        check_final_state(state, TerminalClaim::Transaction { commitment })?;
        Ok(())
    }
}
