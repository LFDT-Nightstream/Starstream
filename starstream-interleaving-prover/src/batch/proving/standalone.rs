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
    LiveInterleaving, PreparedInterleaving, ProofConfig, capture_inputs, check_final_state,
    encoded_run::EncodedRun,
};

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
        let commitment = transaction_commitment(statement, roots)?.map(pgl_runs::Fq::reduce);
        check_final_state(state, TerminalClaim::Transaction { commitment })?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ccs::layout::COL_EFFECT_ARENA_LEN_AFTER;
    use crate::ivc_state::CoroutineId::{Coord, Utxo};
    use crate::proving::{Limits, method_dictionary};
    use pgl_runs::{Fq, live::LiveError};
    use starstream_interleaving_spec::Step;

    #[test]
    #[ignore = "requires the trusted F′ and interleaving packages; run in release mode"]
    fn signed_transaction_proof_round_trip() -> Result<()> {
        let (mut trace, mut statement) = crate::transaction::tests::fixture();
        trace.0.insert(4, Step::AssertSignedBy { key: 17 });
        statement.signers.extend([0, 17]);
        let roots = crate::commitment::tests::expected(
            &Trace::new(trace.0[..7].to_vec()),
            &[Utxo(0), Coord(1), Coord(1), Coord(1), Utxo(0)],
        );
        let config = ProofConfig::for_limits(Limits::SMALL_DEFAULTS, 16)?;
        let fprime = std::env::var("PGL_LIVE_FPRIME")?;
        let memory = std::env::var("PGL_LIVE_INTERLEAVING")?;
        let prover = InterleavingProver::new(config.clone(), fprime.as_ref(), memory.as_ref())?;
        let proof = prover.prove(&trace, &statement, &roots)?;
        drop(prover);
        let methods = method_dictionary(&trace);
        let verifier = InterleavingVerifier::new(config, fprime.as_ref(), memory.as_ref())?;
        verifier.verify(&methods, &proof, &statement, &roots)?;
        let wire = proof.to_bytes()?;
        let mut decoded = InterleavingProof::from_bytes(&wire)?;
        assert_eq!(decoded.to_bytes()?, wire);
        verifier.verify(&methods, &decoded, &statement, &roots)?;
        assert!(InterleavingProof::from_bytes(&wire[..wire.len() - 1]).is_err());
        let mut changed_statement = statement.clone();
        changed_statement.signers.remove(&17);
        assert!(
            verifier
                .verify(&methods, &proof, &changed_statement, &roots)
                .is_err()
        );
        let mut changed_statement = statement.clone();
        changed_statement.outputs[0].storage.0[0] += 1;
        assert!(
            verifier
                .verify(&methods, &proof, &changed_statement, &roots)
                .is_err()
        );
        let mut changed_roots = roots.clone();
        changed_roots.values_mut().next().unwrap()[0] += 1;
        assert!(
            verifier
                .verify(&methods, &proof, &statement, &changed_roots)
                .is_err()
        );
        let mut other_methods = methods.clone();
        other_methods.push(MethodHash([u32::MAX; 8]));
        assert!(
            verifier
                .verify(&other_methods, &proof, &statement, &roots)
                .is_err()
        );
        let mut corrupted = wire;
        *corrupted.last_mut().unwrap() ^= 1;
        assert!(
            InterleavingProof::from_bytes(&corrupted)
                .and_then(|p| verifier.verify(&methods, &p, &statement, &roots))
                .is_err()
        );
        let mut claim = decoded.claim.decode()?;
        claim.final_state[crate::proving::tests::carried_index(COL_EFFECT_ARENA_LEN_AFTER)] +=
            Fq::ONE;
        claim.zn = protogalattice::state_digest(&claim.final_state, &claim.final_words);
        decoded.claim = EncodedRun::from(&claim);
        let rejected = verifier
            .verify(&methods, &decoded, &statement, &roots)
            .unwrap_err();
        assert!(
            matches!(
                rejected.downcast_ref::<LiveError>(),
                Some(LiveError::Proof(_))
            ),
            "{rejected:#}"
        );
        Ok(())
    }
}
