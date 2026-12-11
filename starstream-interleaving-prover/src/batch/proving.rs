//! The interleaving circuit and its witness for ProtogaLattice proofs. Host checks remain
//! the fast diagnostic path.

use super::*;
pub use crate::memory::MemoryId;
use crate::terminal::TerminalClaim;
use pgl_application::FieldOps;
use pgl_application::MemoryPortActivation;
use pgl_application::nebula::{self, R1csApplication, RowRelation, Size};
use starstream_interleaving_spec::{MethodHash, TransactionStatement};
use std::num::NonZeroUsize;

#[derive(Debug, thiserror::Error)]
pub enum ProvingError {
    #[error(transparent)]
    Circuit(#[from] crate::Error),
    #[error(transparent)]
    Backend(#[from] pgl_application::Error),
    #[error(transparent)]
    Application(#[from] nebula::R1csApplicationError),
    #[error(transparent)]
    Binding(#[from] nebula::CatalogBindingError),
    #[error(transparent)]
    Capture(#[from] nebula::SegmentError),
    #[error("cannot prove an empty trace")]
    EmptyTrace,
    #[error("trace requires {segments} segments, but the profile allows {max}")]
    TraceTooLong { segments: usize, max: usize },
    #[error("invalid proof configuration: {0}")]
    Configuration(&'static str),
    #[error("method dictionary must be sorted, unique, and match the normalized trace")]
    MethodDictionary,
}

/// Statistical security that the local profiles ask of the backend.
const MINIMUM_SECURITY_BITS: u32 = 109;

/// The most steps of one proof. One step is a batch of rows, so a
/// transaction has at most `MAX_STEPS * batch_size` rows.
const MAX_STEPS: usize = 64;

/// The geometry with the most segments, halving from `limit`, that the
/// backend accepts at [`MINIMUM_SECURITY_BITS`].
///
/// The backend charges the memory fingerprint term `2 * m_mem / q^2` once per
/// segment, so the memory sizes and the slot count bound the segment count.
fn secure_geometry(
    r: usize,
    mu: usize,
    b_ops: usize,
    n: usize,
    limit: usize,
) -> Option<nebula::Geometry> {
    std::iter::successors(Some(limit), |s_max| Some(s_max / 2))
        .take_while(|s_max| *s_max > 0)
        .filter_map(|s_max| nebula::Geometry::new(r, mu, b_ops, n, s_max))
        .find(|geometry| geometry.segments_security_bits() >= MINIMUM_SECURITY_BITS)
}

/// Verifier-owned circuit configuration.
#[derive(Clone, Debug)]
pub struct ProofConfig {
    pub batch_size: usize,
    pub geometry: nebula::Geometry,
    pub regions: Vec<(MemoryId, nebula::Region)>,
    pub slots: Vec<Vec<usize>>,
}

impl ProofConfig {
    /// Size a local benchmark from its trace, including its statement preloads. This is
    /// not a ledger sizing policy: a verifier must independently accept the
    /// resulting configuration, never take arbitrary prover-supplied sizes.
    pub fn for_trace_benchmark(
        trace: &Trace,
        statement: &TransactionStatement,
        batch_size: usize,
        segment_batches: usize,
    ) -> Result<Self, ProvingError> {
        if !segment_batches.is_power_of_two() {
            return Err(ProvingError::Configuration(
                "benchmark segment length must be a power of two",
            ));
        }
        let batch = Batch::new(batch_size)?;
        let normalized =
            crate::step::normalize_with_inputs(trace, &statement.signers, &statement.output_tokens);
        let packed = batch.pack(&normalized.steps);
        let preload = crate::memory::transaction_preload(&normalized.method_table, statement)?;
        let preload = preload.entries();
        let mut memories = Vec::new();
        for memory in batch.memory.entries() {
            let mut widths = vec![1usize; memory.ports[0].address_columns.len()];
            let mut include = |address: Vec<u64>| {
                for (width, value) in widths.iter_mut().zip(address) {
                    *width = (*width).max((u64::BITS - value.leading_zeros()) as usize);
                }
            };
            for (_, address, _) in preload.iter().filter(|(id, _, _)| *id == memory.id) {
                include(address.iter().map(|x| u64::from(*x)).collect());
            }
            for row in &packed.rows {
                for port in &memory.ports {
                    let active = match port.activation {
                        MemoryPortActivation::Always => true,
                        MemoryPortActivation::When(column) => row[column] == F::ONE,
                        MemoryPortActivation::Unless(column) => row[column] == F::ZERO,
                    };
                    if active {
                        include(
                            port.address_columns
                                .iter()
                                .map(|column| row[*column].as_canonical_u64())
                                .collect(),
                        );
                    }
                }
            }
            if widths.iter().sum::<usize>() >= 32 {
                return Err(ProvingError::Configuration(
                    "benchmark memory region is too large",
                ));
            }
            memories.push((memory.id, memory.kind, widths));
        }
        let (regions, [rom_cells, ram_cells]) = nebula::pack_regions(memories)?;
        let slots = planned_slots(batch_size)?;
        let r = rom_cells
            .max(segment_batches as u64)
            .max(2)
            .next_power_of_two()
            .ilog2() as usize;
        let mu = ram_cells
            .max(rom_cells)
            .max(segment_batches as u64)
            .max(2)
            .next_power_of_two()
            .ilog2() as usize;
        let geometry = secure_geometry(
            r,
            mu,
            slots.len(),
            segment_batches,
            MAX_STEPS / segment_batches,
        )
        .ok_or(ProvingError::Configuration(
            "invalid benchmark memory geometry",
        ))?;
        Ok(Self {
            batch_size,
            geometry,
            regions,
            slots,
        })
    }

    /// Give every port its own operation slot instead of the planned
    /// sharing, and resize the geometry to the larger slot count. This is
    /// the reference that the planned slots are compared against; it is far
    /// more expensive to prove.
    #[cfg(test)]
    fn with_one_slot_per_port(mut self) -> Result<Self, ProvingError> {
        let batch = Batch::new(self.batch_size)?;
        let ports = self.batch_size
            * batch
                .memory
                .entries()
                .iter()
                .map(|memory| memory.ports.len())
                .sum::<usize>();
        self.slots = (0..ports).map(|rank| vec![rank]).collect();
        let g = self.geometry;
        self.geometry = secure_geometry(g.r, g.mu, ports, g.n, MAX_STEPS / g.n).ok_or(
            ProvingError::Configuration("memory geometry exceeds backend limits"),
        )?;
        Ok(self)
    }

    /// Use segments of `segment_batches` batches, keeping the memory sizes.
    pub fn with_segment_batches(mut self, segment_batches: usize) -> Result<Self, ProvingError> {
        let g = self.geometry;
        self.geometry = MAX_STEPS
            .checked_div(segment_batches)
            .and_then(|limit| secure_geometry(g.r, g.mu, g.b_ops, segment_batches, limit))
            .ok_or(ProvingError::Configuration("invalid segment length"))?;
        Ok(self)
    }

    /// Memories sized for transactions within `limits`; a transaction over
    /// a limit has no proof. Each segment contains eight packed batches.
    pub fn for_limits(limits: Limits, batch_size: usize) -> Result<Self, ProvingError> {
        let batch = Batch::new(batch_size)?;
        let (regions, [rom_cells, ram_cells]) = nebula::pack_regions(
            batch
                .memory
                .entries()
                .iter()
                .map(|memory| (memory.id, memory.kind, limits.address_widths(memory.id))),
        )?;
        let slots = planned_slots(batch_size)?;
        let r = rom_cells.max(2).next_power_of_two().ilog2() as usize;
        let mu = ram_cells.max(rom_cells).max(2).next_power_of_two().ilog2() as usize;
        let geometry = secure_geometry(r, mu, slots.len(), 8, MAX_STEPS / 8).ok_or(
            ProvingError::Configuration("memory geometry exceeds backend limits"),
        )?;
        Ok(Self {
            batch_size,
            geometry,
            regions,
            slots,
        })
    }
}

/// Operation slots shared between ports that the relation never activates
/// on the same step.
fn planned_slots(batch_size: usize) -> Result<Vec<Vec<usize>>, ProvingError> {
    crate::memory::planned_slots(
        NonZeroUsize::new(batch_size)
            .ok_or(ProvingError::Circuit(crate::Error::InvalidBatchSize))?,
    )
}

/// Transaction capacity that sizes the memory regions.
///
/// Each limit counts addresses and is rounded up to a power of two. Where
/// the first address is reserved, the usable count is one less; the fields
/// say which.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Limits {
    /// UTXOs the transaction consumes or creates.
    pub utxos: usize,
    pub tokens: usize,
    /// Coordinator instances, counting the transaction context.
    pub coordinators: usize,
    /// Call-stack frames: nested calls plus raised effects being handled.
    pub call_depth: usize,
    /// Resource handles one coroutine may hold.
    pub handles_per_holder: usize,
    /// `try` scopes entered over the whole transaction, plus one: scopes are
    /// never reused and the first address marks the empty chain.
    pub effect_scopes: usize,
    /// Distinct method and effect hashes the transaction names.
    pub methods: usize,
    /// Distinct signer IDs in the verifier-owned ROM.
    pub signers: usize,
    /// Maximum registrations in one UTXO ABI generation, including duplicates.
    pub methods_per_utxo: usize,
}

impl Limits {
    pub const SMALL_DEFAULTS: Self = Self {
        utxos: 32,
        tokens: 32,
        coordinators: 32,
        call_depth: 64,
        handles_per_holder: 16,
        effect_scopes: 16,
        methods: 32,
        signers: 32,
        methods_per_utxo: 16,
    };

    fn address_widths(&self, memory: MemoryId) -> Vec<usize> {
        let bits = |count: usize| count.max(2).next_power_of_two().ilog2() as usize;
        // Wide enough for the local index plus the two kind bits.
        let packed_id = bits(self.utxos.max(self.coordinators).max(self.tokens)) + 2;
        match memory {
            MemoryId::InstanceStack
            | MemoryId::CallStackCaller
            | MemoryId::CallStackEffectIndex
            | MemoryId::CallStackIsEffect
            | MemoryId::CallStackConstructor
            | MemoryId::CallStackSavedPhase
            | MemoryId::CallStackSavedEffectHead
            | MemoryId::CallStackSavedEffectDepth => vec![bits(self.call_depth)],
            MemoryId::CallStackEffectArgument => vec![bits(self.call_depth) + 3],
            MemoryId::EffectScopeParent
            | MemoryId::EffectScopeOwner
            | MemoryId::EffectScopeFrameId => vec![bits(self.effect_scopes)],
            MemoryId::EffectRegistered => vec![bits(self.effect_scopes), bits(self.methods)],
            MemoryId::AbiMethodCount | MemoryId::AbiGeneration => vec![bits(self.utxos)],
            MemoryId::AbiMethodByOrdinal => vec![bits(self.utxos), bits(self.methods_per_utxo)],
            MemoryId::SignerKey => vec![bits(self.signers * crate::ccs::layout::SIGNER_KEY_LIMBS)],
            MemoryId::SignerPresent => vec![bits(self.signers)],
            MemoryId::MethodMembership => vec![bits(self.utxos), bits(self.methods)],
            MemoryId::MethodTable => vec![bits(self.methods) + 3],
            MemoryId::ResourceResolver => vec![packed_id, bits(self.handles_per_holder)],
            MemoryId::TokenOwner | MemoryId::TokenInterface => vec![bits(self.tokens) + 2],
            MemoryId::TokenTraceCommitments => vec![bits(self.tokens) + 3],
            MemoryId::UtxoTraceCommitments => vec![bits(self.utxos) + 3],
            MemoryId::CoordTraceCommitments => vec![bits(self.coordinators) + 3],
        }
    }
}

fn application(
    batch: &Batch,
    config: &ProofConfig,
) -> Result<R1csApplication<MemoryId>, ProvingError> {
    Ok(R1csApplication::new(
        RowRelation::of(batch.relation.r1cs())?,
        &batch.continuity,
        &batch.memory,
        Size {
            geometry: config.geometry,
            rows: NonZeroUsize::new(batch.size)
                .ok_or(ProvingError::Circuit(crate::Error::InvalidBatchSize))?,
            regions: config.regions.clone(),
            slots: config.slots.clone(),
        },
    )?)
}

fn program(
    app: &R1csApplication<MemoryId>,
    methods: &[MethodHash],
    statement: &TransactionStatement,
) -> Result<nebula::Program, ProvingError> {
    if methods.windows(2).any(|pair| pair[0].0 >= pair[1].0) {
        return Err(ProvingError::MethodDictionary);
    }
    let preload = crate::memory::transaction_preload(methods, statement)?;
    Ok(app.program(&preload)?)
}

/// Dictionary used by normalization. A verifier must agree on this table
/// independently; deriving it from the trace is suitable for local tests.
pub fn method_dictionary(trace: &Trace) -> Vec<MethodHash> {
    crate::step::method_table(trace)
}

fn prepare_transaction(
    batch: &Batch,
    app: &R1csApplication<MemoryId>,
    geometry: &nebula::Geometry,
    trace: &Trace,
    statement: &TransactionStatement,
    roots: super::Roots<'_>,
) -> Result<(nebula::Program, PackedWitness), ProvingError> {
    let normalized =
        crate::step::normalize_with_inputs(trace, &statement.signers, &statement.output_tokens);
    let padding = normalized
        .steps
        .last()
        .ok_or(ProvingError::EmptyTrace)?
        .padding_after();
    let program = program(app, &normalized.method_table, statement)?;
    let mut packed = super::check_normalized(
        batch,
        normalized,
        roots,
        Some(statement),
        &statement.signers,
    )?;
    pad_to_segments(batch, &mut packed, padding, geometry)?;
    Ok((program, packed))
}

type PreparedInterleaving = (
    nebula::Program,
    Vec<Vec<nebula::live::Step>>,
    nebula::live::Statement,
);

struct LiveInterleaving {
    batch: Batch,
    config: ProofConfig,
    app: R1csApplication<MemoryId>,
}

impl LiveInterleaving {
    fn new(config: ProofConfig) -> Result<Self, ProvingError> {
        let batch = Batch::new(config.batch_size)?;
        let app = application(&batch, &config)?;
        Ok(Self { batch, config, app })
    }

    fn circuit(&self) -> Result<nebula::live::Circuit, ProvingError> {
        Ok(nebula::live::circuit(
            &self.config.geometry,
            &self.app,
            &self.app,
            self.batch.relation.columns(),
        )?)
    }

    fn geometry(&self) -> nebula::Geometry {
        self.config.geometry
    }

    /// The program of a transaction with the verifier's method dictionary `methods`: its ROM
    /// holds the dictionary and the statement's preloads, such as its signers and input tokens.
    fn program(
        &self,
        methods: &[MethodHash],
        statement: &TransactionStatement,
    ) -> Result<nebula::Program, ProvingError> {
        program(&self.app, methods, statement)
    }

    /// The verifier's initial state for the method dictionary `methods`.
    fn initial_words(&self, methods: &[MethodHash]) -> Vec<u64> {
        state_words(&initial_state(methods))
    }

    fn prepare(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: &crate::TraceCommitments,
    ) -> Result<PreparedInterleaving, ProvingError> {
        self.prepare_roots(trace, statement, super::Roots::Expected(Some(roots)))
    }

    /// Extract the communication roots from the checked finalization rows.
    fn prepare_with_finalized_roots(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
    ) -> Result<(PreparedInterleaving, crate::TraceCommitments), ProvingError> {
        let mut roots = crate::TraceCommitments::new();
        let prepared =
            self.prepare_roots(trace, statement, super::Roots::FromFinalization(&mut roots))?;
        Ok((prepared, roots))
    }

    fn prepare_roots(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: super::Roots<'_>,
    ) -> Result<PreparedInterleaving, ProvingError> {
        let geometry = &self.config.geometry;
        let (program, packed) =
            prepare_transaction(&self.batch, &self.app, geometry, trace, statement, roots)?;
        let methods = method_dictionary(trace);
        let mut run =
            nebula::live::Run::new(self.app.clone(), &program, self.initial_words(&methods));
        let segments = packed
            .rows
            .chunks(geometry.n * self.batch.size)
            .map(|segment| {
                run.segment(&step_inputs(&self.batch, segment)?)
                    .map_err(Into::into)
            })
            .collect::<Result<_, ProvingError>>()?;
        let statement = run.statement();
        Ok((program, segments, statement))
    }
}

/// The backend's input of each step: its rows in the step layout.
fn step_inputs(batch: &Batch, rows: &[Vec<F>]) -> Result<Vec<Vec<F>>, ProvingError> {
    let width = batch.relation.columns().column_count();
    rows.chunks(batch.size)
        .map(|step| {
            let step: Vec<&[F]> = step.iter().map(Vec::as_slice).collect();
            Ok(nebula::SharedColumns::NONE.step_witness(width, COL_ONE, &step, |_| 0)?)
        })
        .collect()
}

/// Fill the final segment with padding rows, preserving the terminal state.
fn pad_to_segments(
    batch: &Batch,
    packed: &mut PackedWitness,
    padding: Wit,
    geometry: &nebula::Geometry,
) -> Result<(), ProvingError> {
    if packed.rows.is_empty() {
        return Err(ProvingError::EmptyTrace);
    }
    let segment_rows = geometry.n * batch.size;
    let segments = packed.rows.len().div_ceil(segment_rows);
    if segments > geometry.s_max {
        return Err(ProvingError::TraceTooLong {
            segments,
            max: geometry.s_max,
        });
    }
    if !packed.rows.len().is_multiple_of(segment_rows) {
        let pad = crate::witness::build_witness_vector(&padding);
        packed.rows.resize(segments * segment_rows, pad);
        packed.origins.resize(packed.rows.len(), None);
    }
    Ok(())
}

fn state_words(state: &[F]) -> Vec<u64> {
    state.iter().map(FieldOps::as_canonical_u64).collect()
}

// Verifier-owned initial state, independent of the witness being proved.
// An added carried column must acquire an explicit initialization here.
fn initial_state(methods: &[MethodHash]) -> Vec<F> {
    build_ivc_state_continuity_links()
        .iter()
        .flat_map(|group| &group.links)
        .map(|link| match link.next_step_column {
            COL_METHOD_DICTIONARY_LEN_BEFORE => F::from_usize(methods.len()),
            // The transaction context has the turn, with an empty call stack.
            COL_CURR_BEFORE => crate::ivc_state::CoroutineId::Coord(0).field(),
            COL_CURR_PHASE_BEFORE => F::from_u8(crate::ivc_state::CurrPhase::Executing.value()),
            COL_LAST_INPUT_HAS_ABI_BEFORE => F::ONE,
            // Coord(0) is the transaction context: scripts start at Coord(1).
            COL_NEXT_COORD_ID_BEFORE | COL_COORD_CURSOR_BEFORE => F::ONE,
            COL_CALL_SP_BEFORE
            | COL_INSTANCE_DEPTH_BEFORE
            | COL_EFFECT_HEAD_BEFORE
            | COL_EFFECT_DEPTH_BEFORE
            | COL_EFFECT_ARENA_LEN_BEFORE
            | COL_NEXT_TOKEN_ID_BEFORE
            | COL_NEXT_UTXO_ID_BEFORE
            | COL_TX_PHASE_BEFORE
            | COL_ABI_READ_REMAINING_BEFORE
            | COL_ABI_READ_ORDINAL_BEFORE
            | COL_OUTPUT_CURSOR_BEFORE => F::ZERO,
            column
                if COL_PENDING_RESOURCES_BEFORE.contains(&column)
                    || COL_IO_BEFORE.contains(&column)
                    || COL_PENDING_VALUE_BEFORE.contains(&column)
                    || COL_PENDING_METHOD_BEFORE.contains(&column) =>
            {
                F::ZERO
            }
            column => panic!("missing canonical initial value for carried column {column}"),
        })
        .collect()
}

#[derive(Debug, PartialEq, Eq, thiserror::Error)]
enum FinalClaimError {
    #[error("final-state length is {actual}, expected {expected}")]
    LengthMismatch { expected: usize, actual: usize },
    #[error(transparent)]
    Terminal(#[from] Unsatisfied),
}

fn check_final_state(
    final_state: &[F],
    expected_terminal: TerminalClaim,
) -> Result<(), FinalClaimError> {
    let groups = build_ivc_state_continuity_links();
    let links = groups
        .iter()
        .flat_map(|group| &group.links)
        .collect::<Vec<_>>();
    if final_state.len() != links.len() {
        return Err(FinalClaimError::LengthMismatch {
            expected: links.len(),
            actual: final_state.len(),
        });
    }
    expected_terminal.check(|column| {
        let index = links
            .iter()
            .position(|link| link.previous_step_column == column)
            .expect("terminal columns are carried");
        final_state[index]
    })?;
    Ok(())
}

#[cfg(test)]
mod tests;

pub mod capture_inputs;
mod encoded_run;
mod standalone;
pub use standalone::{CompressedInterleavingProof, InterleavingProver, InterleavingVerifier};
