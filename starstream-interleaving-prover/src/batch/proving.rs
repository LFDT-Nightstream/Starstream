//! Transaction-bound Nebula proofs. Host checks remain the fast diagnostic path.

use super::*;
pub use crate::memory::MemoryId;
use crate::terminal::TerminalClaim;
use neo_application::MemoryPortActivation;
use nightstream::Engine;
use nightstream::nebula::{self, R1csApplication, RowRelation, Size};
use p3_field::PrimeField64;
use starstream_interleaving_spec::{MethodHash, TransactionStatement};
use std::num::NonZeroUsize;

#[derive(Debug, thiserror::Error)]
pub enum ProvingError {
    #[error(transparent)]
    Circuit(#[from] crate::Error),
    #[error(transparent)]
    Backend(#[from] nightstream::Error),
    #[error(transparent)]
    Application(#[from] nebula::R1csApplicationError),
    #[error(transparent)]
    Binding(#[from] nebula::CatalogBindingError),
    #[error(transparent)]
    Prove(#[from] nebula::ProveError),
    #[error(transparent)]
    Verification(#[from] nebula::VerifyError),
    #[error(transparent)]
    FinalClaim(#[from] FinalClaimError),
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

/// The most steps of one proof. Up to 65 steps a proof never reaches a
/// refresh fold, and the backend then compresses it in its light form, with
/// two claims instead of three. That is about three times faster to compress
/// and twenty times faster to verify. One step is a batch of rows, so a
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
    pub engine: Engine,
    pub minimum_security_bits: u32,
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
        let normalized = crate::step::normalize_with_inputs(
            trace,
            &statement.signers,
            &statement.output_tokens,
        )?;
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
            engine: Engine::Optimized,
            minimum_security_bits: MINIMUM_SECURITY_BITS,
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

    /// Report circuit dimensions without assembling or preparing a prover.
    pub fn size_parts(&self) -> Result<Vec<nebula::SizePart>, ProvingError> {
        let batch = Batch::new(self.batch_size)?;
        let app = application(&batch, self)?;
        Ok(nebula::size_parts(&self.geometry, &app)?)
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
            engine: Engine::Optimized,
            minimum_security_bits: MINIMUM_SECURITY_BITS,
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

pub struct InterleavingProof {
    pub proof: nebula::Proof,
    // Authenticated by the memory verifier; terminal projection is checked below.
    pub final_state: Vec<F>,
}

/// An [`InterleavingProof`] after compression: much smaller and cheaper to
/// verify, at the cost of a compression pass by the prover.
pub struct CompressedInterleavingProof {
    pub proof: nebula::FinalProof,
    // Authenticated by the memory verifier, as in `InterleavingProof`.
    pub final_state: Vec<F>,
}

impl CompressedInterleavingProof {
    /// Encode a little-endian u32 word count, u64 state words, then the backend proof.
    pub fn to_bytes(&self) -> Result<Vec<u8>, ProvingError> {
        let words = u32::try_from(self.final_state.len())
            .map_err(|_| ProvingError::Configuration("final state is too long to encode"))?;
        let mut bytes = words.to_le_bytes().to_vec();
        for word in &self.final_state {
            bytes.extend(word.as_canonical_u64().to_le_bytes());
        }
        bytes.extend(self.proof.to_bytes()?);
        Ok(bytes)
    }

    /// Decode canonical field elements; call
    /// [`InterleavingProofContext::verify_compressed`] to verify the proof.
    pub fn from_bytes(bytes: &[u8]) -> Result<Self, ProvingError> {
        let malformed = ProvingError::Configuration("malformed compressed interleaving proof");
        let Some((words, rest)) = bytes.split_first_chunk::<4>() else {
            return Err(malformed);
        };
        let words = u32::from_le_bytes(*words) as usize;
        let Some((state, proof)) = words
            .checked_mul(8)
            .and_then(|length| rest.split_at_checked(length))
        else {
            return Err(malformed);
        };
        let final_state = state
            .as_chunks::<8>()
            .0
            .iter()
            .map(|chunk| u64::from_le_bytes(*chunk))
            .map(|word| (word < F::ORDER_U64).then(|| F::new(word)))
            .collect::<Option<Vec<_>>>()
            .ok_or(malformed)?;
        Ok(Self {
            proof: nebula::FinalProof::from_bytes(proof)?,
            final_state,
        })
    }
}

/// A reusable circuit; each proof binds its own method dictionary as memory preload.
pub struct InterleavingProofContext {
    batch: Batch,
    config: ProofConfig,
    app: R1csApplication<MemoryId>,
    prover: nebula::Prover<R1csApplication<MemoryId>>,
    verifier: nebula::Verifier<R1csApplication<MemoryId>>,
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

impl InterleavingProofContext {
    pub fn new(config: ProofConfig) -> Result<Self, ProvingError> {
        let batch = Batch::new(config.batch_size)?;
        let app = application(&batch, &config)?;
        let circuit = nebula::Circuit::compile(config.geometry, app.clone())?;
        let prover = circuit.prover(config.engine, config.minimum_security_bits)?;
        let verifier = circuit.verifier(config.engine, config.minimum_security_bits)?;
        Ok(Self {
            batch,
            config,
            app,
            prover,
            verifier,
        })
    }

    /// Prove using the trace's [`method_dictionary`].
    pub fn prove(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: &crate::TraceCommitments,
    ) -> Result<InterleavingProof, ProvingError> {
        self.prove_transaction(trace, statement, super::Roots::Expected(Some(roots)))
    }

    /// Return the final communication roots from the checked transaction rows.
    /// The caller must match these against the terminal states of its Wasm instances.
    pub fn prove_with_finalized_roots(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
    ) -> Result<(InterleavingProof, crate::TraceCommitments), ProvingError> {
        let mut roots = crate::TraceCommitments::new();
        let proof =
            self.prove_transaction(trace, statement, super::Roots::FromFinalization(&mut roots))?;
        Ok((proof, roots))
    }

    fn prove_transaction(
        &self,
        trace: &Trace,
        statement: &TransactionStatement,
        roots: super::Roots<'_>,
    ) -> Result<InterleavingProof, ProvingError> {
        let normalized = crate::step::normalize_with_inputs(
            trace,
            &statement.signers,
            &statement.output_tokens,
        )?;
        let padding = normalized
            .steps
            .last()
            .ok_or(ProvingError::EmptyTrace)?
            .padding_after();
        let initial = initial_state(&normalized.method_table);
        let program = program(&self.app, &normalized.method_table, statement)?;
        let mut packed = super::check_normalized(
            &self.batch,
            normalized,
            roots,
            Some(statement),
            &statement.signers,
        )?;
        let final_state = final_state(&self.batch, &packed);
        pad_to_segments(&self.batch, &mut packed, padding, &self.config.geometry)?;
        let mut run = self.prover.start(&program, state_words(&initial))?;
        let segment_rows = self.config.geometry.n * self.batch.size;
        for segment in packed.rows.chunks(segment_rows) {
            run.segment(&step_inputs(&self.batch, segment)?)?;
        }
        Ok(InterleavingProof {
            proof: run.finish()?,
            final_state,
        })
    }

    /// `methods` must be the verifier's expected dictionary.
    pub fn verify(
        &self,
        methods: &[MethodHash],
        proof: &InterleavingProof,
        statement: &TransactionStatement,
        roots: &crate::TraceCommitments,
    ) -> Result<(), ProvingError> {
        check_transaction_claim(&proof.final_state, statement, roots)?;
        self.verifier.verify(
            &program(&self.app, methods, statement)?,
            &state_words(&initial_state(methods)),
            &state_words(&proof.final_state),
            &proof.proof,
        )?;
        Ok(())
    }

    /// The prover's compression key. It depends only on the configuration,
    /// so one key serves every proof of this context.
    pub fn compression_setup(&self) -> Result<nightstream::CompressionSetup, ProvingError> {
        Ok(self.prover.compression_setup()?)
    }

    /// The verifier's compression key, with the same scope as the setup.
    pub fn compression_key(&self) -> Result<nightstream::CompressionKey, ProvingError> {
        Ok(self.verifier.compression_key()?)
    }

    pub fn compress(
        &self,
        proof: &InterleavingProof,
        setup: &nightstream::CompressionSetup,
    ) -> Result<CompressedInterleavingProof, ProvingError> {
        Ok(CompressedInterleavingProof {
            proof: self.prover.compress(&proof.proof, setup)?,
            final_state: proof.final_state.clone(),
        })
    }

    /// Verify a compressed proof against the same claim as [`Self::verify`].
    pub fn verify_compressed(
        &self,
        methods: &[MethodHash],
        proof: &CompressedInterleavingProof,
        key: &nightstream::CompressionKey,
        statement: &TransactionStatement,
        roots: &crate::TraceCommitments,
    ) -> Result<(), ProvingError> {
        check_transaction_claim(&proof.final_state, statement, roots)?;
        self.verifier.verify_final(
            &program(&self.app, methods, statement)?,
            &state_words(&initial_state(methods)),
            &state_words(&proof.final_state),
            key,
            &proof.proof,
        )?;
        Ok(())
    }
}

/// The final state must be the finished transaction that commits to
/// `statement` and `roots`.
fn check_transaction_claim(
    final_state: &[F],
    statement: &TransactionStatement,
    roots: &crate::TraceCommitments,
) -> Result<(), ProvingError> {
    let expected = crate::transaction_commitment(statement, roots)?.map(F::new);
    check_final_state(
        final_state,
        TerminalClaim::Transaction {
            commitment: expected,
        },
    )?;
    Ok(())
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
    state.iter().map(PrimeField64::as_canonical_u64).collect()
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

fn final_state(batch: &Batch, packed: &PackedWitness) -> Vec<F> {
    let last = packed.rows.last().expect("nonempty execution");
    batch
        .continuity
        .links()
        .map(|link| last[link.previous_step_column])
        .collect()
}

#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum FinalClaimError {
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
