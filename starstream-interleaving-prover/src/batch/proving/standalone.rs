//! Compressed proofs of the interleaving alone. The caller must bind the expected
//! coroutine roots to its independently verified WASM executions.
use super::{LiveInterleaving, ProofConfig, check_transaction_state};
use crate::TraceCommitments;
use anyhow::{Result, ensure};
use minicbor::{Decode, Encode};
use pgl_starstream::{
    Fq,
    live::{
        MemoryOpening, RunClaim, Statement, Transaction, TransactionProof, TransactionProver,
        TransactionVerifier, application::canonical_state,
    },
};
use starstream_interleaving_spec::{MethodHash, Trace, TransactionStatement};
use std::path::Path;

const ORDERED_CIRCUIT: bool = match option_env!("STARSTREAM_PROOF_CIRCUIT") {
    None => true,
    Some(name) => match name.as_bytes() {
        b"ordered" => true,
        b"committed" => false,
        _ => panic!("STARSTREAM_PROOF_CIRCUIT must be ordered or committed"),
    },
};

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

/// Proves interleavings for one program ROM and circuit configuration.
pub struct InterleavingProver {
    application: LiveInterleaving,
    context: TransactionProver,
}

impl InterleavingProver {
    pub fn new(
        config: ProofConfig,
        fprime: &Path,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<Self> {
        let application = LiveInterleaving::new(config)?;
        let template = application.template(&application.program(methods, statement)?)?;
        let load = if ORDERED_CIRCUIT {
            TransactionProver::load_ordered
        } else {
            TransactionProver::load
        };
        let context = load(fprime, &[], &template)?;
        Ok(Self {
            application,
            context,
        })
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
        let execution = self
            .application
            .execution(self.application.prepare(trace, statement, roots)?)?;
        let mut run = self.context.start();
        run.push(&Transaction::new(&[], &execution))?;
        let mut proof = run.compress()?;
        let claim = proof
            .runs
            .pop()
            .ok_or_else(|| anyhow::anyhow!("missing interleaving claim"))?;
        let MemoryOpening::Commitment(commitment) = claim.memory else {
            anyhow::bail!("expected committed RAM")
        };
        Ok(CompressedInterleavingProof {
            steps: claim.steps,
            final_state: claim.final_state.into_iter().map(Fq::get).collect(),
            ram_commitment: commitment.map(Fq::get),
            proof: proof.joint,
        })
    }
}

/// Verifier built from the expected circuit, trusted F′ package and program ROM.
pub struct InterleavingVerifier {
    application: LiveInterleaving,
    verifier: TransactionVerifier,
}

impl InterleavingVerifier {
    pub fn new(
        config: ProofConfig,
        fprime: &Path,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<Self> {
        let application = LiveInterleaving::new(config)?;
        let template = application.template(&application.program(methods, statement)?)?;
        let load = if ORDERED_CIRCUIT {
            TransactionVerifier::load_ordered
        } else {
            TransactionVerifier::load
        };
        let verifier = load(fprime, &[], &template)?;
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
    pub(super) fn verify(
        &self,
        verifier: &TransactionVerifier,
        methods: &[MethodHash],
        proof: &CompressedInterleavingProof,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        let program = self.program(methods, statement)?;
        let start = self.start(&program, methods)?;
        let [a, b, c, d] = proof.ram_commitment;
        let field = |word| {
            Fq::from_canonical(word).ok_or_else(|| anyhow::anyhow!("noncanonical RAM commitment"))
        };
        let claim = RunClaim {
            steps: proof.steps,
            final_state: canonical_state(&proof.final_state)?,
            memory: MemoryOpening::Commitment([field(a)?, field(b)?, field(c)?, field(d)?]),
        };
        let proof = TransactionProof {
            runs: vec![claim],
            joint: proof.proof.clone(),
            timings: Default::default(),
        };
        verifier.verify(&[Statement::new(&[], &start)], &proof)?;
        check_transaction_state(&proof.runs[0].final_state, statement, roots)
    }
}
