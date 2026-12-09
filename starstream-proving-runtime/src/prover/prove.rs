//! ProtogaLattice proofs of a captured transaction: one joint proof of its Wasm runs and
//! its interleaving run.
//!
//! Verification uses independently prepared programs and entry states.
//! The caller still authenticates the component bytes and transaction statement.

mod pgl;
pub use pgl::{
    EncodedPglPiecewiseProof, EncodedPglProof, PglInputs, PglPackages, PglPiecewiseProof, PglProof,
    PglTransactionProver, WasmProfile,
};

use std::collections::BTreeMap;
use std::time::{Duration, Instant};

use pgl_application::nebula;
use pgl_wasm::nebula::{WasmApplication, WasmSize, WasmStep};
use pgl_wasm::{CommChainState, WasmStepState, WasmVmStep, WasmtimeTraceState};
use starstream_interleaving_prover::proving::{Limits, ProofConfig, method_dictionary};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments};
use starstream_interleaving_spec::{MethodHash, TransactionStatement};
use wasmtime::error::Context as _;
use wasmtime::{bail, ensure};

use crate::{CapturedExecution, PreparedVerification};

/// Interleaving rows of one proof step.
const BATCH_SIZE: usize = 16;

struct WasmInput {
    index: u32,
    preload: pgl_wasm::WasmMemoryPreload,
    size: WasmSize,
    program: nebula::Program,
    initial: WasmStepState,
    last: WasmStepState,
    trace: Vec<WasmVmStep>,
}

impl WasmInput {
    fn from_capture_with(
        index: u32,
        captured: &WasmtimeTraceState,
        make_program: impl FnOnce(
            WasmSize,
            &pgl_wasm::WasmMemoryPreload,
        ) -> wasmtime::Result<nebula::Program>,
        select: impl FnOnce(&pgl_wasm::WasmMemoryPreload, &[WasmVmStep]) -> wasmtime::Result<WasmSize>,
    ) -> wasmtime::Result<Self> {
        let artifacts = captured.artifacts();
        let trace = pgl_wasm::traces_from_wasmtime_steps_with_host_events(
            captured.steps(),
            artifacts,
            CommChainState::default(),
        )
        .map_err(|error| wasmtime::format_err!("failed to normalize instance {index}: {error}"))?;
        let last = trace
            .last()
            .with_context(|| format!("instance {index} ran nothing"))?
            .state_after;
        ensure!(
            last.is_terminal() && !last.trapped,
            "instance {index} did not run to completion"
        );

        let mut preload = pgl_wasm::preload_from_program_artifacts(artifacts);
        pgl_wasm::memory_semantics::preload_host_event_tables(
            &mut preload,
            &artifacts.host_event_bindings,
            artifacts,
        );
        let entry_fref = captured
            .steps()
            .first()
            .and_then(|row| row.current_function_ref)
            .with_context(|| format!("instance {index} has no entry function"))?;
        let entry_pc = artifacts
            .tables
            .function_entries
            .iter()
            .find(|&&(fref, _)| fref == u64::from(entry_fref))
            .map(|&(_, pc)| pc)
            .with_context(|| format!("instance {index} enters an unknown function"))?;
        let initial = pgl_wasm::host_event_top_level_initial_state(
            &artifacts.tables,
            entry_pc,
            &artifacts.host_event_bindings,
            entry_fref,
            CommChainState::default(),
        )
        .map_err(|error| wasmtime::format_err!("instance {index}: {error}"))?;
        ensure!(
            trace[0].state_before == initial,
            "instance {index} does not start at its entry function"
        );

        let size = select(&preload, &trace)
            .map_err(|error| wasmtime::format_err!("instance {index}: {error}"))?;
        let program = make_program(size, &preload)?;
        Ok(Self {
            index,
            preload,
            size,
            program,
            initial,
            last,
            trace,
        })
    }

    fn segments(
        &self,
    ) -> wasmtime::Result<impl Iterator<Item = wasmtime::Result<Vec<WasmStep>>> + '_> {
        let index = self.index;
        Ok(self.size.segments(&self.trace)?.map(move |segment| {
            segment.map_err(|error| wasmtime::format_err!("instance {index}: {error}"))
        }))
    }
}

/// Coroutine IDs in captured instance order.
fn coroutine_ids(execution: &CapturedExecution) -> wasmtime::Result<Vec<CoroutineId>> {
    let transaction = &execution.transaction;
    let mut ids = vec![None; execution.traces.len()];
    let utxos = (0..).map(CoroutineId::Utxo).zip(&transaction.utxos);
    // Coord(0) is the transaction context, so the entry script is Coord(1).
    let coordinators = (1..).map(CoroutineId::Coord).zip(&transaction.coordinators);
    let tokens = (0..).map(CoroutineId::Token).zip(&transaction.tokens);
    for (id, process) in utxos.chain(tokens).chain(coordinators) {
        let slot = ids
            .get_mut(process.0)
            .context("the interleaving names a trace that was not captured")?;
        ensure!(slot.is_none(), "one trace has two coroutine ids");
        *slot = Some(id);
    }
    ids.into_iter()
        .map(|id| id.context("a captured trace is not part of the transaction"))
        .collect()
}
