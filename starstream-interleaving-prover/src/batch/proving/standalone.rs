//! Compressed proofs of the interleaving alone. The caller must bind the expected
//! coroutine roots to its independently verified WASM executions.
use std::{path::Path, time::Duration};

use anyhow::{Result, ensure};
use minicbor::{Decode, Encode};
use pgl_runs::{
    Segment,
    live::{CreateContext, CreateVerifier, LiveProof},
};

use super::{
    LiveInterleaving, PreparedInterleaving, ProofConfig, capture_inputs, check_final_state,
    encoded_run::EncodedRun,
};

use crate::{TraceCommitments, terminal::TerminalClaim, transaction_commitment};
use starstream_interleaving_spec::{MethodHash, Trace, TransactionStatement};

/// A single interleaving claim and its compressed argument, transferable to another verifier.
#[derive(Encode, Decode)]
pub struct CompressedInterleavingProof {
    #[n(0)]
    pub(super) claim: EncodedRun,
    #[cbor(n(1), with = "minicbor::bytes")]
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

/// A prover prepared with trusted F′ and interleaving packages.
pub struct InterleavingProver {
    application: LiveInterleaving,
    template: Segment,
    context: CreateContext,
}

impl InterleavingProver {
    pub fn new(config: ProofConfig, fprime: &Path, memory: &Path) -> Result<Self> {
        let application = LiveInterleaving::new(config)?;
        let mut template =
            capture_inputs::template(&application.geometry(), application.circuit()?)?;
        let context = CreateContext::load_sizes(fprime, &[], memory, &template)?;
        template.rows = Vec::new();
        template.declared_boolean = Vec::new();
        Ok(Self {
            application,
            template,
            context,
        })
    }

    /// Require Metal for every compressed proof produced by this context.
    pub fn require_metal(&mut self) -> Result<()> {
        Ok(self.context.require_metal()?)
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
        (program, steps, claim): PreparedInterleaving,
    ) -> Result<(CompressedInterleavingProof, Duration)> {
        let segments = capture_inputs::segments(
            &self.template,
            &self.application.geometry(),
            &program,
            steps,
            claim,
        )?;
        let proof = self.context.prove(&[], &segments, false)?;
        let [claim] = proof.runs.as_slice() else {
            anyhow::bail!("expected one interleaving claim")
        };
        Ok((
            CompressedInterleavingProof {
                claim: EncodedRun::from(claim),
                proof: proof.joint,
            },
            proof.timings.joint,
        ))
    }
}

/// Independent verifier built from the expected circuit and trusted packages.
pub struct InterleavingVerifier {
    application: LiveInterleaving,
    verifier: CreateVerifier,
}

impl InterleavingVerifier {
    pub fn new(config: ProofConfig, fprime: &Path, memory: &Path) -> Result<Self> {
        let application = LiveInterleaving::new(config)?;
        let template = capture_inputs::template(&application.geometry(), application.circuit()?)?;
        let verifier = CreateVerifier::load_sizes(fprime, &[], memory, &template)?;
        Ok(Self {
            application,
            verifier,
        })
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
        verifier: &CreateVerifier,
        methods: &[MethodHash],
        proof: &CompressedInterleavingProof,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        let program = self.program(methods, statement)?;
        let start =
            capture_inputs::run_start(self.geometry(), &program, self.initial_words(methods))?;
        let proof = LiveProof {
            joint: proof.proof.clone(),
            runs: vec![proof.claim.clone().decode()?],
            standalone: vec![],
            timings: Default::default(),
        };
        let verified = verifier.verify(&[], &start, &proof)?;
        let state = &verified.interleaving().claim().final_state;
        let commitment = transaction_commitment(statement, roots)?.map(pgl_runs::Fq::reduce);
        check_final_state(state, TerminalClaim::Transaction { commitment })?;
        Ok(())
    }
}
