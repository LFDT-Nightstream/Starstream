//! Compressed proofs of the interleaving alone. The caller must bind the expected
//! coroutine roots to its independently verified WASM executions.
use std::path::Path;

use anyhow::{Result, ensure};
use minicbor::{Decode, Encode};
use pgl_runs::{
    Segment,
    live::{CreateContext, CreateVerifier, LiveProof},
};

use super::{
    LiveInterleaving, PreparedInterleaving, ProofConfig, capture_inputs, encoded_run::EncodedRun,
};
use crate::ivc_state::build_ivc_state_continuity_links;
use crate::{TraceCommitments, terminal::TerminalClaim, transaction_commitment};
use starstream_interleaving_spec::{MethodHash, Trace, TransactionStatement};

/// A single interleaving claim and its compressed argument, transferable to another verifier.
#[derive(Encode, Decode)]
pub struct InterleavingProof {
    #[n(0)]
    claim: EncodedRun,
    #[cbor(n(1), with = "minicbor::bytes")]
    proof: Vec<u8>,
}

impl InterleavingProof {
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

    /// Prove a finished transaction trace against the caller's expected roots.
    pub fn prove(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<InterleavingProof> {
        self.prove_prepared(self.application.prepare(trace, statement, roots)?)
    }

    /// Return roots from the checked finalization rows for comparison with the WASM proofs.
    pub fn prove_with_finalized_roots(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
    ) -> Result<(InterleavingProof, TraceCommitments)> {
        let (prepared, roots) = self
            .application
            .prepare_with_finalized_roots(trace, statement)?;
        Ok((self.prove_prepared(prepared)?, roots))
    }

    fn prove_prepared(
        &self,
        (program, steps, claim): PreparedInterleaving,
    ) -> Result<InterleavingProof> {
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
        Ok(InterleavingProof {
            claim: EncodedRun::from(claim),
            proof: proof.joint,
        })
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
        proof: &InterleavingProof,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        let program = self.application.program(methods, statement)?;
        let start = capture_inputs::run_start(
            self.application.geometry(),
            &program,
            self.application.initial_words(methods),
        )?;
        let proof = LiveProof {
            joint: proof.proof.clone(),
            runs: vec![proof.claim.clone().decode()?],
            standalone: vec![],
            timings: Default::default(),
        };
        let verified = self.verifier.verify(&[], &start, &proof)?;
        let state = &verified.interleaving().claim().final_state;
        let columns: Vec<_> = build_ivc_state_continuity_links()
            .into_iter()
            .flat_map(|g| g.links.into_iter().map(|link| link.previous_step_column))
            .collect();
        ensure!(
            columns.len() == state.len(),
            "unexpected interleaving final state width"
        );
        let commitment = transaction_commitment(statement, roots)?.map(pgl_runs::Fq::reduce);
        TerminalClaim::Transaction { commitment }.check(|column| {
            state[columns
                .iter()
                .position(|&carried| carried == column)
                .expect("terminal columns are carried")]
        })?;
        Ok(())
    }
}
