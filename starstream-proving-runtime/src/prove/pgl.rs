use std::collections::BTreeSet;
use std::path::PathBuf;

use minicbor::{Decode, Encode};
use nightstream::PrimeField64;
use nightstream::application::Affine;
use nightstream::nebula::live as capture;
use pgl_starstream::live::{
    CreateContext, CreateVerifier, LiveProof, PiecewiseProof, ProveTimings, RunClaim, RunStart,
    SetupTimings, VerifyTimings, WasmPackage,
};
use pgl_starstream::{
    Coroutine, Form, Fq, MemoryGeometry, MemoryPlan, OpSlot, R1csRow, ScanSlot, Segment, Statement,
    StepTrace,
};
use starstream_interleaving_prover::proving::LiveInterleaving;

use super::*;
mod automatic;
use automatic::Shape;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum CircuitProfile {
    Fixed(WasmSize),
    Automatic(Shape),
}

impl CircuitProfile {
    fn geometry(self) -> wasmtime::Result<nebula::Geometry> {
        match self {
            Self::Fixed(size) => Ok(size.geometry()),
            Self::Automatic(shape) => shape.geometry(),
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Fixed(size) => fixed_name(size),
            Self::Automatic(_) => "automatic",
        }
    }
}

/// WASM circuit selection for PGL transaction proofs.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum WasmProfile {
    /// Use the smallest named circuit that fits each run.
    #[default]
    Smallest,
    Micro,
    Small,
    Medium,
    Large,
    /// Specialize the joint circuit to the capture, falling back to a fitting named size.
    Automatic,
}

impl WasmProfile {
    fn fixed_size(self) -> Option<WasmSize> {
        match self {
            Self::Smallest | Self::Automatic => None,
            Self::Micro => Some(WasmSize::Micro),
            Self::Small => Some(WasmSize::Small),
            Self::Medium => Some(WasmSize::Medium),
            Self::Large => Some(WasmSize::Large),
        }
    }
}

pub struct PglPackages {
    pub fprime: PathBuf,
    pub wasm: BTreeMap<WasmSize, PathBuf>,
    pub interleaving: PathBuf,
}

pub struct PglTransactionProver {
    packages: PglPackages,
    commitment_key_budget: usize,
    applications: BTreeMap<WasmSize, WasmApplication>,
    wasm_profile: WasmProfile,
    automatic: Option<automatic::Packages>,
    active: Option<automatic::Application>,
    verifying_application: Option<automatic::Application>,
    interleaving: LiveInterleaving,
    prover: Option<ProverCache>,
    verifier: Option<(BTreeSet<CircuitProfile>, CreateVerifier)>,
    record_inputs: bool,
}

struct ProverCache {
    prepared_key_bytes: usize,
    context: CreateContext,
    wasm: BTreeMap<CircuitProfile, Segment>,
    interleaving: Segment,
}

#[derive(Clone)]
pub struct PglProof {
    proof: LiveProof,
    headers: Vec<WasmHeader>,
    automatic: Option<Shape>,
    pub sizing: Duration,
    methods: Vec<MethodHash>,
    pub prepare: Duration,
    pub setup: Option<SetupTimings>,
    pub setup_wall: Duration,
    /// The joint proof path, including its live preparation and cold setup.
    pub joint_wall: Duration,
    /// Set after `PglTransactionProver::record_inputs`.
    pub inputs: Option<Box<PglInputs>>,
}

/// What one proof passed to the PGL prover, in transaction order.
#[derive(Clone)]
pub struct PglInputs {
    /// The templates built by this proof's setup, with their rows, by profile name
    /// (`small`, `automatic`, `interleaving`). Empty when the proof reused the setup.
    pub templates: Vec<(&'static str, Segment)>,
    pub wasm: Vec<(Coroutine, Vec<Segment>)>,
    pub interleaving: Vec<Segment>,
}

/// Experimental proof that keeps the logical run claim and links two one-step pieces.
#[derive(Clone)]
pub struct PglPiecewiseProof {
    proof: PglProof,
    midpoints: Vec<[Fq; 4]>,
}

#[derive(Encode, Decode)]
pub struct EncodedPglPiecewiseProof {
    #[n(0)]
    version: u8,
    #[n(1)]
    proof: EncodedPglProof,
    #[n(2)]
    midpoints: Vec<[u64; 4]>,
}

impl PglPiecewiseProof {
    pub fn encode_proof(&self) -> EncodedPglPiecewiseProof {
        EncodedPglPiecewiseProof {
            version: PiecewiseProof::VERSION,
            proof: self.proof.encode_proof(),
            midpoints: self.midpoints.iter().map(|m| m.map(Fq::get)).collect(),
        }
    }
    pub fn logical(&self) -> &PglProof {
        &self.proof
    }
}

impl EncodedPglPiecewiseProof {
    pub fn circuit_sizes(&self) -> wasmtime::Result<Vec<WasmSize>> {
        self.validate_shape()?;
        self.proof.circuit_sizes()
    }
    fn validate_shape(&self) -> wasmtime::Result<()> {
        ensure!(
            self.version == PiecewiseProof::VERSION,
            "unknown piecewise PGL proof version"
        );
        ensure!(
            self.proof.standalone.is_empty(),
            "piecewise proof cannot contain standalone proofs"
        );
        ensure!(
            self.midpoints.len() == 2
                && self.proof.headers.len() == 2
                && self.proof.runs.len() == 3,
            "expected two WASM runs and one interleaving run"
        );
        ensure!(
            self.proof
                .runs
                .iter()
                .map(|r| (r.steps, r.segments))
                .eq([(2, 1), (2, 1), (1, 1)]),
            "invalid linked create run lengths"
        );
        Ok(())
    }
    pub fn decode_proof(self) -> wasmtime::Result<PglPiecewiseProof> {
        self.validate_shape()?;
        let midpoints = self
            .midpoints
            .into_iter()
            .map(|m| {
                m.into_iter()
                    .map(|w| Fq::from_canonical(w).context("noncanonical PGL midpoint"))
                    .collect::<wasmtime::Result<Vec<_>>>()?
                    .try_into()
                    .map_err(|_| wasmtime::format_err!("invalid midpoint width"))
            })
            .collect::<wasmtime::Result<_>>()?;
        Ok(PglPiecewiseProof {
            proof: self.proof.decode_proof()?,
            midpoints,
        })
    }
}

#[derive(Clone, Encode, Decode)]
struct WasmHeader {
    #[n(0)]
    coroutine: u32,
    #[n(1)]
    program: [u64; 4],
    #[n(2)]
    entry: u32,
    #[n(3)]
    profile: u8,
}

/// Public claims and one joint proof. Standalone proofs are optional diagnostics.
#[derive(Encode, Decode)]
pub struct EncodedPglProof {
    #[n(0)]
    headers: Vec<WasmHeader>,
    #[n(1)]
    methods: Vec<[u32; 8]>,
    #[n(2)]
    runs: Vec<EncodedRun>,
    #[cbor(n(3), with = "minicbor::bytes")]
    joint: Vec<u8>,
    #[n(4)]
    standalone: Vec<minicbor::bytes::ByteVec>,
    #[n(5)]
    automatic: Option<Shape>,
}

#[derive(Encode, Decode)]
struct EncodedRun {
    #[n(0)]
    steps: u32,
    #[n(1)]
    segments: u64,
    #[n(2)]
    z0: [u64; 4],
    #[n(3)]
    zn: [u64; 4],
    #[n(4)]
    final_state: Vec<u64>,
    #[n(5)]
    final_words: Vec<u64>,
}

impl PglProof {
    /// Trace-selected memory dimensions, when the automatic circuit was used.
    pub fn automatic_geometry(&self) -> Option<MemoryGeometry> {
        self.automatic
            .and_then(|shape| shape.geometry().ok())
            .map(|g| geometry(&g))
    }

    pub fn circuit_sizes(&self) -> wasmtime::Result<Vec<WasmSize>> {
        self.headers.iter().map(WasmHeader::size).collect()
    }

    pub fn component_sizes(&self) -> (usize, Vec<usize>) {
        (
            self.proof.joint.len(),
            self.proof.standalone.iter().map(Vec::len).collect(),
        )
    }

    pub fn timings(&self) -> &ProveTimings {
        &self.proof.timings
    }

    /// The public claim of each WASM run in transaction order, then the interleaving run.
    pub fn runs(&self) -> &[RunClaim] {
        &self.proof.runs
    }

    pub fn trace_roots(&self) -> wasmtime::Result<TraceCommitments> {
        wasm_roots(&self.headers, &self.proof.runs)
    }

    pub fn commitment(&self, statement: &TransactionStatement) -> wasmtime::Result<[u64; 4]> {
        Ok(starstream_interleaving_prover::transaction_commitment(
            statement,
            &self.trace_roots()?,
        )?)
    }

    pub fn encode_proof(&self) -> EncodedPglProof {
        EncodedPglProof {
            headers: self.headers.clone(),
            automatic: self.automatic,
            methods: self.methods.iter().map(|method| method.0).collect(),
            runs: self.proof.runs.iter().map(EncodedRun::from).collect(),
            joint: self.proof.joint.clone(),
            standalone: self
                .proof
                .standalone
                .iter()
                .cloned()
                .map(Into::into)
                .collect(),
        }
    }
}

impl From<&RunClaim> for EncodedRun {
    fn from(run: &RunClaim) -> Self {
        Self {
            steps: run.steps,
            segments: run.segments,
            z0: run.z0.map(Fq::get),
            zn: run.zn.map(Fq::get),
            final_state: run.final_state.iter().copied().map(Fq::get).collect(),
            final_words: run.final_words.iter().copied().map(Fq::get).collect(),
        }
    }
}

impl EncodedPglProof {
    pub fn circuit_sizes(&self) -> wasmtime::Result<Vec<WasmSize>> {
        if let Some(shape) = self.automatic {
            let g = shape.geometry()?;
            ensure!(
                !self.headers.is_empty() && self.runs.len() == self.headers.len() + 1,
                "invalid automatic run count"
            );
            for run in &self.runs[..self.headers.len()] {
                ensure!(
                    (1..=g.s_max as u64).contains(&run.segments)
                        && u64::from(run.steps) == run.segments,
                    "invalid automatic run length"
                );
            }
        }

        self.headers.iter().map(WasmHeader::size).collect()
    }

    pub fn decode_proof(self) -> wasmtime::Result<PglProof> {
        let words = |words: Vec<u64>| {
            words
                .into_iter()
                .map(|word| Fq::from_canonical(word).context("noncanonical PGL field word"))
                .collect::<wasmtime::Result<Vec<_>>>()
        };
        let runs = self
            .runs
            .into_iter()
            .map(|run| {
                Ok(RunClaim {
                    steps: run.steps,
                    segments: run.segments,
                    z0: words(run.z0.to_vec())?.try_into().unwrap(),
                    zn: words(run.zn.to_vec())?.try_into().unwrap(),
                    final_state: words(run.final_state)?,
                    final_words: words(run.final_words)?
                        .try_into()
                        .map_err(|_| wasmtime::format_err!("wrong PGL carry width"))?,
                })
            })
            .collect::<wasmtime::Result<_>>()?;
        Ok(PglProof {
            headers: self.headers,
            automatic: self.automatic,
            sizing: Duration::ZERO,
            methods: self.methods.into_iter().map(MethodHash).collect(),
            proof: LiveProof {
                joint: self.joint,
                standalone: self.standalone.into_iter().map(Into::into).collect(),
                runs,
                timings: ProveTimings::default(),
            },
            prepare: Duration::ZERO,
            setup: None,
            setup_wall: Duration::ZERO,
            joint_wall: Duration::ZERO,
            inputs: None,
        })
    }
}

impl PglTransactionProver {
    pub fn new(packages: PglPackages) -> wasmtime::Result<Self> {
        Self::with_commitment_key_budget(packages, 0)
    }

    /// Retain at most this many bytes of prepared public-key evaluations across live captures.
    pub fn with_commitment_key_budget(
        packages: PglPackages,
        commitment_key_budget: usize,
    ) -> wasmtime::Result<Self> {
        let applications = packages
            .wasm
            .keys()
            .map(|&size| Ok((size, size.application()?)))
            .collect::<wasmtime::Result<_>>()?;
        Ok(Self {
            packages,
            commitment_key_budget,
            applications,
            wasm_profile: WasmProfile::default(),
            automatic: None,
            active: None,
            verifying_application: None,
            interleaving: LiveInterleaving::new(ProofConfig::for_limits(
                Limits::SMALL_DEFAULTS,
                BATCH_SIZE,
            )?)?,
            prover: None,
            verifier: None,
            record_inputs: false,
        })
    }

    /// Keep a copy of the PGL prover's inputs in each subsequent proof (`PglProof::inputs`).
    pub fn record_inputs(&mut self) {
        self.record_inputs = true;
    }

    /// Select the profile for subsequent proofs. A named profile must fit every run.
    /// Automatic requires a configured package cache and emitter. Piecewise proofs use
    /// fitting named circuits when the selected profile is Automatic.
    pub fn set_wasm_profile(&mut self, profile: WasmProfile) -> wasmtime::Result<()> {
        ensure!(
            profile != WasmProfile::Automatic || self.automatic.is_some(),
            "configure the WASM package cache and emitter before selecting Automatic"
        );
        self.wasm_profile = profile;
        Ok(())
    }

    /// Set the package locations used by the prover and verifier. The cache and
    /// Lean package emitter must both be controlled by the operator. A new shape requires
    /// circuit setup. A verifier with an empty cache can run the emitter in temporary storage
    /// before the final proof check. Call `require_installed_verifier_packages` to disable this.
    pub fn configure_wasm_packages(&mut self, cache: PathBuf, emitter: PathBuf) {
        self.automatic = Some(automatic::Packages {
            cache,
            emitter,
            installed_only: false,
            fixed: BTreeMap::new(),
        });
        self.active = None;
        self.verifying_application = None;
        self.prover = None;
        self.verifier = None;
    }

    /// Configure the WASM packages and select the Automatic profile.
    pub fn enable_automatic(&mut self, cache: PathBuf, emitter: PathBuf) {
        self.configure_wasm_packages(cache, emitter);
        self.wasm_profile = WasmProfile::Automatic;
    }

    /// Reject verifier package cache misses, including named fallback profiles. Provers may
    /// continue to populate the configured cache from locally captured executions.
    pub fn require_installed_verifier_packages(&mut self) -> wasmtime::Result<()> {
        let config = self
            .automatic
            .as_mut()
            .context("automatic circuits are disabled")?;
        config.installed_only = true;
        config
            .fixed
            .retain(|_, pkg| matches!(pkg, automatic::PackageDirectory::Installed(_)));
        self.active = None;
        self.verifying_application = None;
        self.verifier = None;
        Ok(())
    }

    fn application(&self, profile: CircuitProfile) -> wasmtime::Result<&WasmApplication> {
        match profile {
            CircuitProfile::Fixed(size) => self
                .applications
                .get(&size)
                .context("missing fixed WASM application"),
            CircuitProfile::Automatic(shape) => self
                .active
                .as_ref()
                .filter(|active| active.shape == shape)
                .map(|active| &active.app)
                .context("missing automatic WASM application"),
        }
    }

    fn activate(&mut self, shape: Shape, g: &nebula::Geometry) -> wasmtime::Result<()> {
        ensure!(
            self.automatic.is_some(),
            "automatic WASM circuits are disabled"
        );
        if self
            .active
            .as_ref()
            .is_none_or(|active| active.shape != shape)
        {
            let app = shape.application(g)?;
            self.active = Some(automatic::Application {
                shape,
                app,
                package: None,
            });
        }
        Ok(())
    }

    fn ensure_fixed_package(&mut self, size: WasmSize, prover: bool) -> wasmtime::Result<()> {
        if self.packages.wasm.contains_key(&size) {
            return Ok(());
        }
        let config = self
            .automatic
            .as_mut()
            .context("missing fixed WASM memory package")?;
        if let Some(package) = config.fixed.get_mut(&size) {
            if prover {
                package.publish()?;
            }
            return Ok(());
        }
        let app = match self.applications.entry(size) {
            std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::btree_map::Entry::Vacant(entry) => entry.insert(size.application()?),
        };
        let name = fixed_name(size);
        let width = nebula::Application::width(app);
        let key = format!("v1-{name}-w{width}");
        let package = config.emit(&key, name, width, &[1], prover)?;
        config.fixed.insert(size, package);
        Ok(())
    }

    fn prepare_package(&mut self, prover: bool) -> wasmtime::Result<()> {
        let active = self
            .active
            .as_mut()
            .context("missing automatic WASM application")?;
        if let Some(package) = &mut active.package {
            if prover {
                package.publish()?;
            }
        } else {
            let g = active.shape.geometry()?;
            active.package = Some(
                self.automatic
                    .as_ref()
                    .context("automatic circuits disabled")?
                    .directory(
                        active.shape,
                        &g,
                        nebula::Application::width(&active.app),
                        prover,
                    )?,
            );
        }
        Ok(())
    }

    pub fn prepared_key_bytes(&self) -> usize {
        self.prover
            .as_ref()
            .map_or(0, |cache| cache.prepared_key_bytes)
    }

    /// Prove the captured transaction using the configured WASM profile.
    pub fn prove(
        &mut self,
        registry: &neo_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
        standalone: bool,
    ) -> wasmtime::Result<PglProof> {
        Ok(self.prove_inner(registry, execution, standalone, false)?.0)
    }

    pub fn prove_pieces(
        &mut self,
        registry: &neo_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
    ) -> wasmtime::Result<PglPiecewiseProof> {
        let (proof, midpoints) = self.prove_inner(registry, execution, false, true)?;
        Ok(PglPiecewiseProof { proof, midpoints })
    }

    fn prove_inner(
        &mut self,
        registry: &neo_wasm::WasmtimeTraceRegistry,
        execution: &CapturedExecution,
        standalone: bool,
        pieces: bool,
    ) -> wasmtime::Result<(PglProof, Vec<[Fq; 4]>)> {
        let started = Instant::now();
        let transaction = &execution.transaction;
        let coroutines = coroutine_ids(execution)?;
        let instances = registry
            .instances()
            .context("failed to capture trace")?
            .collect::<Vec<_>>();
        ensure!(
            instances.len() == coroutines.len(),
            "captured instances do not match the transaction"
        );
        use rayon::prelude::*;
        let mut widths = automatic::Widths::default();
        let mut sizing = Duration::ZERO;
        let profile = self.wasm_profile;
        let choose_automatic = profile == WasmProfile::Automatic && !pieces;
        let mut inputs = instances
            .into_iter()
            .zip(coroutines)
            .map(|((index, captured), coroutine)| {
                let input = WasmInput::from_capture_with(
                    index,
                    captured,
                    |size, preload| {
                        let app = match self.applications.entry(size) {
                            std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
                            std::collections::btree_map::Entry::Vacant(entry) => {
                                entry.insert(size.application()?)
                            }
                        };
                        Ok(app.program(preload)?)
                    },
                    |preload, trace| {
                        let selection = Instant::now();
                        let size = if choose_automatic {
                            let (size, observed) = automatic::Widths::for_run(preload, trace)?;
                            widths.include(observed);
                            size
                        } else if let Some(size) = profile.fixed_size() {
                            automatic::Widths::require_fit(size, preload, trace)?
                        } else {
                            WasmSize::for_run(preload, trace)?
                        };
                        sizing += selection.elapsed();
                        Ok(size)
                    },
                )?;
                Ok((input, coroutine))
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        let selection = Instant::now();
        let automatic = choose_automatic
            .then(|| {
                automatic::Shape::select(
                    widths,
                    inputs
                        .iter()
                        .map(|(input, _)| input.trace.len())
                        .max()
                        .unwrap_or(0),
                )
            })
            .flatten();
        sizing += selection.elapsed();
        if let Some(shape) = automatic {
            for (input, _) in &mut inputs {
                let source_profile = shape.source_profile(&input.preload)?;
                if source_profile != input.size {
                    input.size = source_profile;
                    let app = match self.applications.entry(source_profile) {
                        std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
                        std::collections::btree_map::Entry::Vacant(entry) => {
                            entry.insert(source_profile.application()?)
                        }
                    };
                    input.program = app.program(&input.preload)?;
                }
            }
            self.activate(shape, &shape.geometry()?)?;
            self.prepare_package(true)?;
        } else {
            for (input, _) in &inputs {
                self.ensure_fixed_package(input.size, true)?;
            }
        }
        let profile =
            |size| automatic.map_or(CircuitProfile::Fixed(size), CircuitProfile::Automatic);
        let mut prepare = started.elapsed();
        let required = inputs
            .iter()
            .map(|(input, _)| profile(input.size))
            .collect::<BTreeSet<_>>();
        let cached = self
            .prover
            .iter()
            .flat_map(|cache| cache.wasm.keys().copied())
            .collect::<BTreeSet<_>>();
        let mut setup = None;
        let mut setup_wall = Duration::ZERO;
        let mut templates = Vec::new();
        if self.prover.is_none() || !required.is_subset(&cached) {
            self.prover = None;
            let setup_start = Instant::now();
            let sizes = required;
            let (mut wasm, mut interleaving) = self.templates(&sizes)?;
            let circuits = pgl_starstream::live::CreateCircuits::load(
                &self.packages.fprime,
                &self.wasm_packages(&wasm),
                &self.packages.interleaving,
                &interleaving,
            )
            .map_err(pgl_error)?;
            if self.record_inputs {
                templates = wasm
                    .iter()
                    .map(|(profile, template)| (profile.name(), template.clone()))
                    .chain([("interleaving", interleaving.clone())])
                    .collect();
            }
            for segment in wasm.values_mut().chain([&mut interleaving]) {
                segment.rows = Vec::new();
                segment.declared_boolean = Vec::new();
            }
            let mut context = circuits.into_prover().map_err(pgl_error)?;
            let prepared_key_bytes = context.prepare_commitment_key(self.commitment_key_budget);
            setup = Some(context.setup_timings().clone());
            setup_wall = setup_start.elapsed();
            self.prover = Some(ProverCache {
                prepared_key_bytes,
                context,
                wasm,
                interleaving,
            });
        }
        let prepare_start = Instant::now();
        let roots: TraceCommitments = inputs
            .iter()
            .map(|(input, coroutine)| (coroutine.encoded(), input.last.comm_chain))
            .collect();
        let context = self.prover.as_ref().expect("initialized above");
        let wasm_templates = &context.wasm;
        let prepare_wasm = |(input, coroutine): (WasmInput, CoroutineId)| -> wasmtime::Result<_> {
            let size = input.size;
            let profile = profile(size);
            let app = self.application(profile)?;
            let custom_program = automatic.map(|_| app.program(&input.preload)).transpose()?;
            let program = custom_program.as_ref().unwrap_or(&input.program);
            let mut run = capture::Run::new(app.clone(), program, input.initial);
            let steps = if let Some(shape) = automatic {
                input
                    .trace
                    .chunks(shape.rows().get())
                    .map(|part| {
                        Ok(run.segment(&neo_wasm::nebula::step_inputs(part, 1, shape.rows())?)?)
                    })
                    .collect::<wasmtime::Result<Vec<_>>>()?
            } else {
                input
                    .segments()?
                    .map(|segment| Ok(run.segment(&segment?)?))
                    .collect::<wasmtime::Result<Vec<_>>>()?
            };
            let packed = coroutine.encoded();
            let header = WasmHeader {
                coroutine: packed,
                program: input.program.d_init().map(|word| word.as_canonical_u64()),
                entry: input.initial.host_callee_fref,
                profile: profile_tag(size),
            };
            Ok((
                header,
                (
                    Coroutine::from_packed(packed),
                    segments(
                        &wasm_templates[&profile],
                        &profile.geometry()?,
                        program,
                        steps,
                        run.statement(),
                    )?,
                ),
            ))
        };

        let methods = method_dictionary(&transaction.trace);
        let interleaving_app = &self.interleaving;
        let il_template = &context.interleaving;
        let prepare_interleaving = || -> wasmtime::Result<_> {
            let (program, steps, statement) =
                interleaving_app.prepare(&transaction.trace, &transaction.statement, &roots)?;
            segments(
                il_template,
                &interleaving_app.geometry(),
                &program,
                steps,
                statement,
            )
        };
        let (wasm, interleaving) =
            if inputs.len() == 2 && std::env::var_os("PGL_PARALLEL_SEGMENTS").is_some() {
                let (wasm, il) = rayon::join(
                    || {
                        inputs
                            .into_par_iter()
                            .map(prepare_wasm)
                            .collect::<wasmtime::Result<Vec<_>>>()
                    },
                    prepare_interleaving,
                );
                (wasm?, il?)
            } else {
                let wasm = inputs
                    .into_iter()
                    .map(prepare_wasm)
                    .collect::<wasmtime::Result<Vec<_>>>()?;
                (wasm, prepare_interleaving()?)
            };
        let (headers, wasm): (Vec<_>, Vec<_>) = wasm.into_iter().unzip();
        prepare += prepare_start.elapsed();
        let (proof, midpoints) = if pieces {
            let p = context
                .context
                .prove_pieces(&wasm, &interleaving)
                .map_err(pgl_error)?;
            (
                LiveProof {
                    joint: p.joint,
                    runs: p.runs,
                    standalone: Vec::new(),
                    timings: p.timings,
                },
                p.midpoints,
            )
        } else {
            (
                context
                    .context
                    .prove(&wasm, &interleaving, standalone)
                    .map_err(pgl_error)?,
                Vec::new(),
            )
        };
        let joint_wall = started.elapsed() - proof.timings.standalone.iter().sum::<Duration>();
        ensure!(
            wasm_roots(&headers, &proof.runs)? == roots,
            "PGL proof roots differ from the captured execution"
        );
        let inputs = self.record_inputs.then(|| {
            Box::new(PglInputs {
                templates,
                wasm,
                interleaving,
            })
        });
        Ok((
            PglProof {
                proof,
                headers,
                automatic,
                sizing,
                methods,
                prepare,
                setup,
                setup_wall,
                joint_wall,
                inputs,
            },
            midpoints,
        ))
    }

    pub fn verify(
        &mut self,
        proof: &PglProof,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<VerifyTimings> {
        self.verify_inner(proof, None, expected, statement)
    }

    pub fn verify_pieces(
        &mut self,
        proof: &PglPiecewiseProof,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<VerifyTimings> {
        self.verify_inner(&proof.proof, Some(&proof.midpoints), expected, statement)
    }

    fn verify_inner(
        &mut self,
        proof: &PglProof,
        midpoints: Option<&[[Fq; 4]]>,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<VerifyTimings> {
        if self.prover.is_some()
            && proof.automatic.is_some_and(|shape| {
                self.active
                    .as_ref()
                    .is_none_or(|active| active.shape != shape)
            })
        {
            std::mem::swap(&mut self.active, &mut self.verifying_application);
            let result = self.verify_with_application(proof, midpoints, expected, statement);
            std::mem::swap(&mut self.active, &mut self.verifying_application);
            return result;
        }
        self.verify_with_application(proof, midpoints, expected, statement)
    }

    fn verify_with_application(
        &mut self,
        proof: &PglProof,
        midpoints: Option<&[[Fq; 4]]>,
        expected: &PreparedVerification,
        statement: &TransactionStatement,
    ) -> wasmtime::Result<VerifyTimings> {
        ensure!(
            expected.input_count() == statement.inputs.len(),
            "missing verification program for a transaction input"
        );
        let sizes = proof.circuit_sizes()?;
        let sources = proof
            .headers
            .iter()
            .zip(&sizes)
            .map(|(header, &size)| {
                let (source, initial) = expected.resolve_source(
                    header.coroutine,
                    size,
                    header.program,
                    header.entry,
                )?;
                if let Some(shape) = proof.automatic {
                    ensure!(
                        shape.source_profile(&source.preload)? == size,
                        "noncanonical source profile for automatic WASM proof"
                    );
                }
                Ok((header, size, source, initial))
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        if let Some(shape) = proof.automatic {
            let g = shape.geometry()?;
            ensure!(
                !sizes.is_empty() && proof.proof.runs.len() == sizes.len() + 1,
                "wrong automatic run count"
            );
            for run in &proof.proof.runs[..sizes.len()] {
                ensure!(
                    (1..=g.s_max as u64).contains(&run.segments)
                        && u64::from(run.steps) == run.segments,
                    "wrong automatic run length"
                );
            }
            self.activate(shape, &g)?;
        }
        let wasm = sources
            .into_iter()
            .map(|(header, size, source, initial)| {
                let profile = proof
                    .automatic
                    .map_or(CircuitProfile::Fixed(size), CircuitProfile::Automatic);
                let program = if proof.automatic.is_some() {
                    Some(self.application(profile)?.program(&source.preload)?)
                } else {
                    None
                };
                Ok((
                    Coroutine::from_packed(header.coroutine),
                    run_start(
                        profile.geometry()?,
                        program.as_ref().unwrap_or(&source.program),
                        neo_wasm::nebula::state_words(*initial),
                    )?,
                ))
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        let program = self.interleaving.program(&proof.methods)?;
        let interleaving = run_start(
            self.interleaving.geometry(),
            &program,
            self.interleaving.initial_words(),
        )?;
        let statement = pgl_statement(statement);
        if proof.automatic.is_some() {
            self.prepare_package(false)?;
        } else {
            for &size in &sizes {
                self.ensure_fixed_package(size, false)?;
            }
        }
        let sizes = sizes
            .into_iter()
            .map(|size| {
                proof
                    .automatic
                    .map_or(CircuitProfile::Fixed(size), CircuitProfile::Automatic)
            })
            .collect::<BTreeSet<_>>();
        let verifier = if let Some(prover) = self
            .prover
            .as_ref()
            .filter(|prover| sizes.iter().all(|size| prover.wasm.contains_key(size)))
        {
            prover.context.verifier()
        } else {
            if self
                .verifier
                .as_ref()
                .is_none_or(|(cached, _)| !sizes.is_subset(cached))
            {
                let (wasm, interleaving) = self.templates(&sizes)?;
                let verifier = CreateVerifier::load_sizes(
                    &self.packages.fprime,
                    &self.wasm_packages(&wasm),
                    &self.packages.interleaving,
                    &interleaving,
                )
                .map_err(pgl_error)?;
                self.verifier = Some((sizes, verifier));
            }
            &self.verifier.as_ref().expect("initialized above").1
        };
        if let Some(midpoints) = midpoints {
            let start = Instant::now();
            let p = PiecewiseProof {
                joint: proof.proof.joint.clone(),
                runs: proof.proof.runs.clone(),
                midpoints: midpoints.to_vec(),
                timings: ProveTimings::default(),
            };
            verifier
                .verify_pieces(&statement, &wasm, &interleaving, &p)
                .map_err(pgl_error)?;
            Ok(VerifyTimings {
                joint: start.elapsed(),
                standalone: Vec::new(),
            })
        } else {
            verifier
                .verify(&statement, &wasm, &interleaving, &proof.proof)
                .map_err(pgl_error)
        }
    }

    fn templates(
        &self,
        sizes: &BTreeSet<CircuitProfile>,
    ) -> wasmtime::Result<(BTreeMap<CircuitProfile, Segment>, Segment)> {
        let columns = WasmApplication::columns();
        let wasm = sizes
            .iter()
            .map(|&size| {
                let application = self.application(size)?;
                let geometry = size.geometry()?;
                let circuit =
                    capture::circuit(&geometry, application, application.r1cs(), &columns)?;
                Ok((size, template(&geometry, circuit)?))
            })
            .collect::<wasmtime::Result<_>>()?;
        Ok((
            wasm,
            template(&self.interleaving.geometry(), self.interleaving.circuit()?)?,
        ))
    }

    fn wasm_packages<'a>(
        &'a self,
        templates: &'a BTreeMap<CircuitProfile, Segment>,
    ) -> Vec<WasmPackage<'a>> {
        templates
            .iter()
            .map(|(&profile, template)| {
                let dir = match profile {
                    CircuitProfile::Fixed(size) => self
                        .packages
                        .wasm
                        .get(&size)
                        .map(|p| p.as_path())
                        .or_else(|| self.automatic.as_ref()?.fixed.get(&size).map(|p| p.path()))
                        .expect("prepared fixed package"),
                    CircuitProfile::Automatic(_) => self
                        .active
                        .as_ref()
                        .and_then(|app| app.package.as_ref())
                        .expect("prepared automatic package")
                        .path(),
                };
                WasmPackage {
                    name: profile.name(),
                    dir,
                    template,
                }
            })
            .collect()
    }
}

impl WasmHeader {
    fn size(&self) -> wasmtime::Result<WasmSize> {
        match self.profile {
            0 => Ok(WasmSize::Micro),
            1 => Ok(WasmSize::Small),
            2 => Ok(WasmSize::Medium),
            3 => Ok(WasmSize::Large),
            _ => bail!("unknown PGL Wasm profile {}", self.profile),
        }
    }
}

fn fixed_name(size: WasmSize) -> &'static str {
    match size {
        WasmSize::Micro => "micro",
        WasmSize::Small => "small",
        WasmSize::Medium => "medium",
        WasmSize::Large => "large",
    }
}

fn profile_tag(size: WasmSize) -> u8 {
    match size {
        WasmSize::Micro => 0,
        WasmSize::Small => 1,
        WasmSize::Medium => 2,
        WasmSize::Large => 3,
    }
}

fn pgl_error(error: impl std::fmt::Display) -> wasmtime::Error {
    wasmtime::format_err!("{error}")
}

fn fq(word: u64) -> Fq {
    Fq::from_canonical(word).expect("Nightstream and PGL use the same field")
}

fn coefficients(words: Vec<nightstream::Fq>) -> Vec<Fq> {
    words
        .into_iter()
        .map(|word| fq(word.as_canonical_u64()))
        .collect()
}

fn geometry(g: &nebula::Geometry) -> MemoryGeometry {
    MemoryGeometry {
        r: g.r,
        mu: g.mu,
        w_ts: g.w_ts,
        b_ops: g.b_ops,
        b_scan: g.b_scan,
        n: g.n,
        s_max: g.s_max,
    }
}

fn run_start(
    g: nebula::Geometry,
    program: &nebula::Program,
    words: Vec<u64>,
) -> wasmtime::Result<RunStart> {
    let (rom, ram) = capture::program_images(program);
    Ok(RunStart {
        plan: MemoryPlan::new(geometry(&g), rom.to_vec(), ram.to_vec())
            .map_err(|error| wasmtime::format_err!("invalid PGL memory plan: {error:?}"))?,
        initial: words.into_iter().map(fq).collect(),
    })
}

fn template(g: &nebula::Geometry, circuit: capture::Circuit) -> wasmtime::Result<Segment> {
    let width = |range: std::ops::Range<usize>| -> wasmtime::Result<std::ops::Range<u32>> {
        Ok(u32::try_from(range.start)?..u32::try_from(range.end)?)
    };
    let form = |affine: Affine| -> wasmtime::Result<Form> {
        let terms = affine
            .terms()
            .iter()
            .map(|(variable, coefficient)| {
                Ok((
                    u32::try_from(variable.index())?,
                    fq(coefficient.as_canonical_u64()),
                ))
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        Ok(Form::new(
            terms,
            fq(affine.constant_term().as_canonical_u64()),
        ))
    };
    let rows = circuit
        .rows
        .into_iter()
        .map(|[a, b, c]| {
            Ok(R1csRow {
                a: form(a)?,
                b: form(b)?,
                c: form(c)?,
            })
        })
        .collect::<wasmtime::Result<Vec<_>>>()?;
    Ok(Segment {
        name: String::new(),
        index: 0,
        segments: 0,
        carry_in: vec![],
        carry_out: vec![],
        state_in: [Fq::ZERO; 4],
        state_out: [Fq::ZERO; 4],
        circuit_rows: rows.len(),
        variables: circuit.variables,
        rows,
        app_in: width(circuit.app_in)?,
        app_out: width(circuit.app_out)?,
        app_aux: width(circuit.app_aux)?,
        op_slots: width(circuit.op_slots)?,
        state: circuit.state,
        declared_boolean: circuit.declared_boolean,
        steps: vec![],
        geometry: geometry(g),
        op_words: circuit.op_words,
        op_fields: circuit.op_fields,
        trace: vec![],
        rom: vec![],
        ram: vec![],
        statement: Statement {
            steps: 0,
            segments: 0,
            final_ts: 0,
            final_root: [Fq::ZERO; 4],
        },
    })
}

fn segments(
    template: &Segment,
    g: &nebula::Geometry,
    program: &nebula::Program,
    source: Vec<Vec<capture::Step>>,
    statement: capture::Statement,
) -> wasmtime::Result<Vec<Segment>> {
    let (rom, ram) = capture::program_images(program);
    let statement = Statement {
        steps: statement.steps,
        segments: statement.segments,
        final_ts: statement.final_ts,
        final_root: statement.final_root.map(|word| fq(word.as_canonical_u64())),
    };
    let segments = source.len();
    source
        .into_iter()
        .enumerate()
        .map(|(index, steps)| {
            let first = steps.first().context("empty captured segment")?;
            let last = steps.last().expect("first present");
            let carry_in = coefficients(first.carry_in.clone());
            let carry_out = coefficients(last.carry_out.clone());
            let state_in = first.state_in.map(|word| fq(word.as_canonical_u64()));
            let state_out = last.state_out.map(|word| fq(word.as_canonical_u64()));
            let (steps, trace) = steps
                .into_iter()
                .map(|step| {
                    (
                        coefficients(step.values),
                        StepTrace {
                            ops: step
                                .ops
                                .into_iter()
                                .map(|[pad, write, ram, addr, vr, vw, rt, _]| OpSlot {
                                    pad: pad == 1,
                                    is_write: write == 1,
                                    is_ram: ram == 1,
                                    addr,
                                    vr,
                                    vw,
                                    rt,
                                })
                                .collect(),
                            initial: step
                                .initial
                                .into_iter()
                                .map(|[value, stamp]| ScanSlot { value, stamp })
                                .collect(),
                            final_: step
                                .final_
                                .into_iter()
                                .map(|[value, stamp]| ScanSlot { value, stamp })
                                .collect(),
                        },
                    )
                })
                .unzip();
            Ok(Segment {
                name: String::new(),
                index,
                segments,
                carry_in,
                carry_out,
                state_in,
                state_out,
                circuit_rows: template.circuit_rows,
                variables: template.variables,
                rows: vec![],
                app_in: template.app_in.clone(),
                app_out: template.app_out.clone(),
                app_aux: template.app_aux.clone(),
                op_slots: template.op_slots.clone(),
                state: template.state.clone(),
                declared_boolean: vec![],
                steps,
                geometry: geometry(g),
                op_words: template.op_words,
                op_fields: template.op_fields,
                trace,
                rom: rom.to_vec(),
                ram: ram.to_vec(),
                statement: statement.clone(),
            })
        })
        .collect()
}

fn wasm_roots(headers: &[WasmHeader], runs: &[RunClaim]) -> wasmtime::Result<TraceCommitments> {
    ensure!(
        headers.len() + 1 == runs.len(),
        "incorrect PGL proof run count"
    );
    let root_start = WasmApplication::columns()
        .families()
        .iter()
        .find(|family| family.name == "COL_COMM_CHAIN_BEFORE")
        .context("missing Wasm trace commitment columns")?
        .start;
    let layout = neo_wasm::build_wasm_relation_layout();
    let start = layout
        .auxiliary
        .continuity
        .links()
        .position(|link| link.next_step_column == root_start)
        .context("missing Wasm trace commitment link")?;
    let roots = headers
        .iter()
        .zip(runs)
        .map(|(header, run)| {
            let root = run
                .final_state
                .get(start..start + 4)
                .context("short PGL final state")?;
            Ok((header.coroutine, std::array::from_fn(|i| root[i].get())))
        })
        .collect::<wasmtime::Result<TraceCommitments>>()?;
    ensure!(
        roots.len() == headers.len(),
        "duplicate PGL proof coroutine"
    );
    Ok(roots)
}

fn pgl_statement(statement: &TransactionStatement) -> pgl_starstream::TransactionStatement {
    pgl_starstream::TransactionStatement {
        entry: pgl_starstream::EntryCall {
            script: statement.entry.script.0,
            arguments: statement.entry.arguments.0,
        },
        inputs: statement
            .inputs
            .iter()
            .map(|input| pgl_starstream::InputUtxo {
                storage: input.storage.0,
                methods: input.methods.iter().map(|method| method.0).collect(),
            })
            .collect(),
        outputs: statement
            .outputs
            .iter()
            .map(|output| pgl_starstream::OutputUtxo {
                utxo: output.utxo,
                storage: output.storage.0,
                methods: output.methods.iter().map(|method| method.0).collect(),
            })
            .collect(),
    }
}
