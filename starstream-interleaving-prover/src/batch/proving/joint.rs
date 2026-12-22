//! The interleaving as one run of a joint transaction proof, beside the WASM runs whose roots it
//! consumes.

use anyhow::Result;
use pgl_starstream::{
    Fq, Run,
    live::{
        RunStart,
        application::{Execution, run_start, template},
    },
};
use starstream_interleaving_spec::{MethodHash, Trace, TransactionStatement};

use super::{LiveInterleaving, check_final_state};
use crate::{TraceCommitments, terminal::TerminalClaim, transaction_commitment};

impl LiveInterleaving {
    /// The trusted relation for the verifier's method dictionary and transaction statement.
    pub fn template(
        &self,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<Run> {
        Ok(template(
            &self.program(methods, statement)?,
            &self.app,
            &self.app,
            self.batch.relation.columns(),
        )?)
    }

    /// The start of the interleaving for the verifier's method dictionary and statement.
    pub fn start(
        &self,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<RunStart> {
        let program = self.program(methods, statement)?;
        Ok(run_start(&program, &self.initial_words(methods))?)
    }

    /// Execute a finished transaction trace against the caller's expected roots.
    pub fn execute(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<Execution> {
        let (program, packed, initial) = self.prepare(trace, statement, roots)?;
        let start = run_start(&program, &initial)?;
        let mut run = pgl_application::nebula::live::Run::new(self.app.clone(), &program, initial);
        let steps = run.steps(&super::step_inputs(&self.batch, &packed.rows)?)?;
        Ok(Execution { start, steps })
    }

    /// Check that `final_state` finishes the expected statement with the expected roots.
    pub fn check_transaction(
        &self,
        final_state: &[Fq],
        statement: &TransactionStatement,
        roots: &TraceCommitments,
    ) -> Result<()> {
        let commitment = transaction_commitment(statement, roots)?.map(Fq::reduce);
        check_final_state(final_state, TerminalClaim::Transaction { commitment })?;
        Ok(())
    }
}
