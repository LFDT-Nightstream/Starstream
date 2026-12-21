use std::ffi::{OsStr, OsString};
use std::fmt;
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, LazyLock, OnceLock};

use serde::{Deserialize, de::DeserializeOwned};
use tempfile::TempDir;

use crate::FIELD_MODULUS;
use crate::trace::{
    MethodHash, Out, ResourceArguments, ResourceHandle, StarstreamValue, Step, Trace,
};

const SPEC_MODULE: &str = "starstream";
const MODULE_NAME: &str = "replay_trace";
const RUN_NAME: &str = "execution_satisfies_spec";

/// `npm install` writes a `.cmd` shim on Windows, which `Command` cannot
/// execute under its extensionless name.
const QUINT_COMMAND: &str = if cfg!(windows) { "quint.cmd" } else { "quint" };

#[derive(Clone, Debug)]
pub struct QuintVerifier {
    quint: OsString,
    staged_spec: Arc<TempDir>,
    next_module: Arc<AtomicU64>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VerificationFailure {
    pub generated_source: String,
    pub stdout: String,
    pub stderr: String,
}

#[derive(Debug, thiserror::Error)]
pub enum QuintError {
    #[cfg(feature = "compare-specs")]
    #[error(transparent)]
    Lean(#[from] crate::lean::ReplayError),

    #[cfg(feature = "compare-specs")]
    #[error("trace replay disagreement: Quint {quint:?}, Lean {lean:?}")]
    Disagreement {
        quint: crate::lean::Verdict,
        lean: crate::lean::Verdict,
    },

    #[error("failed to stage the Quint specification from {from} into {into}: {source}")]
    StageSpec {
        from: PathBuf,
        into: PathBuf,
        #[source]
        source: io::Error,
    },

    #[error("failed to write the generated Quint module to {path}: {source}")]
    WriteModule {
        path: PathBuf,
        #[source]
        source: io::Error,
    },

    #[error(
        "failed to invoke Quint executable `{program}`: {source}\nrun `npm install` in this crate to provide it"
    )]
    Invoke {
        program: String,
        #[source]
        source: io::Error,
    },

    #[error("the generated Quint module failed to typecheck\n{0}")]
    Typecheck(Box<VerificationFailure>),

    #[error("Quint rejected step {index} of the execution trace: {step:?}\n{failure}")]
    RejectedStep {
        index: usize,
        step: Box<Step>,
        failure: Box<VerificationFailure>,
    },

    #[error("the trace failed the final execution or transaction check\n{0}")]
    IncompleteExecution(Box<VerificationFailure>),

    #[error("Quint rejected the execution trace\n{0}")]
    Rejected(Box<VerificationFailure>),

    #[error("Quint did not run `{RUN_NAME}`\n{0}")]
    NotRun(Box<VerificationFailure>),

    #[error("failed to read Quint's ITF trace at {path}: {source}")]
    ReadItf {
        path: PathBuf,
        #[source]
        source: io::Error,
    },

    #[error("failed to decode Quint's ITF trace at {path}: {source}")]
    DecodeItf {
        path: PathBuf,
        #[source]
        source: serde_json::Error,
    },

    #[error("Quint's ITF trace at {path} contains {actual} states, expected {expected}")]
    ItfStepCount {
        path: PathBuf,
        expected: usize,
        actual: usize,
    },

    #[error(
        "`{command}` is Quint {found}, but package.json pins {pinned}; run `npm ci` in this crate"
    )]
    VersionMismatch {
        command: String,
        found: String,
        pinned: &'static str,
    },

    #[error(
        "no runnable Quint at `{command}`, which package.json pins at {pinned}; run `npm ci` in this crate"
    )]
    NoQuint {
        command: String,
        pinned: &'static str,
    },
}

impl fmt::Display for VerificationFailure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "--- generated module ---")?;
        write!(f, "{}", self.generated_source)?;

        for (label, stream) in [("stdout", &self.stdout), ("stderr", &self.stderr)] {
            if !stream.trim().is_empty() {
                writeln!(f, "--- quint {label} ---")?;
                write!(f, "{stream}")?;
            }
        }

        Ok(())
    }
}

impl QuintVerifier {
    /// Returns the local Quint executable, falling back to `PATH`.
    #[must_use]
    pub fn resolved_command() -> OsString {
        let npm_local = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("node_modules")
            .join(".bin")
            .join(QUINT_COMMAND);

        if npm_local.is_file() {
            npm_local.into_os_string()
        } else {
            OsString::from(QUINT_COMMAND)
        }
    }

    /// Stages the specification after verifying the resolved Quint version.
    pub fn new() -> Result<Self, QuintError> {
        let command = Self::resolved_command();
        check_pinned_version(&command)?;

        Self::with_command(command)
    }

    /// Stages the specification with `quint`, without checking its version.
    pub fn with_command(quint: impl AsRef<OsStr>) -> Result<Self, QuintError> {
        let spec_dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("spec");

        let staged_spec = tempfile::tempdir().map_err(|source| QuintError::StageSpec {
            from: spec_dir.clone(),
            into: std::env::temp_dir(),
            source,
        })?;

        copy_files(&spec_dir, staged_spec.path()).map_err(|source| QuintError::StageSpec {
            from: spec_dir,
            into: staged_spec.path().to_owned(),
            source,
        })?;

        Ok(Self {
            quint: quint.as_ref().to_owned(),
            staged_spec: Arc::new(staged_spec),
            next_module: Arc::new(AtomicU64::new(0)),
        })
    }

    /// Replay `trace` through Quint. Success means every concrete transition
    /// was enabled by the specification and the execution reached its terminal
    /// coordinator state.
    pub fn verify(&self, trace: &Trace) -> Result<(), QuintError> {
        self.verify_trace(trace, None)
    }

    /// Replay explicit transaction boundaries against caller-supplied IO.
    pub fn verify_transaction(
        &self,
        trace: &Trace,
        statement: &crate::TransactionStatement,
    ) -> Result<(), QuintError> {
        self.verify_trace(trace, Some(statement))
    }

    fn verify_trace(
        &self,
        trace: &Trace,
        statement: Option<&crate::TransactionStatement>,
    ) -> Result<(), QuintError> {
        let result = self
            .verify_module(trace, render_with_statement(trace, statement))
            .map(|_| ());
        #[cfg(feature = "compare-specs")]
        {
            use crate::lean::Verdict;

            let quint = match &result {
                Ok(()) => Verdict::Accepted,
                Err(QuintError::RejectedStep { index, .. }) => Verdict::RejectedStep(*index),
                Err(QuintError::IncompleteExecution(_)) => Verdict::Incomplete,
                Err(_) => return result,
            };
            let lean = crate::lean::replay(trace, statement)?;
            if lean != quint {
                return Err(QuintError::Disagreement { quint, lean });
            }
        }
        result
    }

    /// Verify an execution trace and deserialize Quint's ITF `state` after each concrete step.
    ///
    /// The state at index `i` is the state immediately after `trace.0[i]`.
    /// The initialization and completion checks are excluded.
    pub fn execution_step_states<T: DeserializeOwned>(
        &self,
        trace: &Trace,
    ) -> Result<Vec<T>, QuintError> {
        let path = self.verify_module(trace, render(trace))?;
        read_step_states(path, trace.0.len())
    }

    /// Verify a transaction and deserialize Quint's ITF `state` after each concrete step.
    ///
    /// The state at index `i` is the state immediately after `trace.0[i]`.
    /// The initialization and completion checks are excluded.
    pub fn transaction_step_states<T: DeserializeOwned>(
        &self,
        trace: &Trace,
        statement: &crate::TransactionStatement,
    ) -> Result<Vec<T>, QuintError> {
        let path = self.verify_module(trace, render_with_statement(trace, Some(statement)))?;
        read_step_states(path, trace.0.len())
    }

    fn verify_module(&self, trace: &Trace, module: RenderedModule) -> Result<PathBuf, QuintError> {
        let id = self.next_module.fetch_add(1, Ordering::Relaxed);

        let module_path = self.staged_spec.path().join(format!("replay_{id}.qnt"));
        fs::write(&module_path, &module.source).map_err(|source| QuintError::WriteModule {
            path: module_path.clone(),
            source,
        })?;

        let module_arg = module_path.display().to_string();

        let typecheck = self.run_quint(&["typecheck", &module_arg])?;
        if !typecheck.status.success() {
            return Err(QuintError::Typecheck(module.failure(&typecheck)));
        }

        let itf_prefix = format!("itf_{id}_");
        let itf_pattern = self
            .staged_spec
            .path()
            .join(format!("{itf_prefix}{{test}}_{{seq}}.json"));

        let test = self.run_quint(&[
            "test",
            &module_arg,
            &format!("--main={MODULE_NAME}"),
            &format!("--match={RUN_NAME}"),
            &format!("--out-itf={}", itf_pattern.display()),
            "--verbosity=3",
            "--backend=typescript",
        ])?;

        if !test.status.success() {
            let failure = module.failure(&test);

            return Err(match diagnose(&failure, &module) {
                Some(Rejection::Step(index)) => QuintError::RejectedStep {
                    index,
                    step: Box::new(trace.0[index].clone()),
                    failure,
                },
                Some(Rejection::Incomplete) => QuintError::IncompleteExecution(failure),
                None => QuintError::Rejected(failure),
            });
        }

        self.test_trace(&itf_prefix)
            .ok_or_else(|| QuintError::NotRun(module.failure(&test)))
    }

    fn test_trace(&self, itf_prefix: &str) -> Option<PathBuf> {
        fs::read_dir(self.staged_spec.path())
            .ok()?
            .flatten()
            .find_map(|entry| {
                entry
                    .file_name()
                    .to_string_lossy()
                    .starts_with(itf_prefix)
                    .then(|| entry.path())
            })
    }

    fn run_quint(&self, args: &[&str]) -> Result<Output, QuintError> {
        let program = self.quint.to_string_lossy().into_owned();

        Command::new(&self.quint)
            .args(args)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .map_err(|source| QuintError::Invoke { program, source })
    }
}

fn read_step_states<T: DeserializeOwned>(
    path: PathBuf,
    steps: usize,
) -> Result<Vec<T>, QuintError> {
    #[derive(Deserialize)]
    struct ItfTrace<T> {
        states: Vec<ItfState<T>>,
    }

    #[derive(Deserialize)]
    struct ItfState<T> {
        state: T,
    }

    let contents = fs::read(&path).map_err(|source| QuintError::ReadItf {
        path: path.clone(),
        source,
    })?;
    let trace: ItfTrace<T> =
        serde_json::from_slice(&contents).map_err(|source| QuintError::DecodeItf {
            path: path.clone(),
            source,
        })?;
    let expected = steps + 2;
    let actual = trace.states.len();
    if actual != expected {
        return Err(QuintError::ItfStepCount {
            path,
            expected,
            actual,
        });
    }
    Ok(trace
        .states
        .into_iter()
        .skip(1)
        .take(steps)
        .map(|row| row.state)
        .collect())
}

fn pinned_version() -> &'static str {
    static PINNED: LazyLock<String> = LazyLock::new(|| {
        let manifest: serde_json::Value =
            serde_json::from_str(include_str!("../package.json")).expect("package.json parses");

        manifest["devDependencies"]["@informalsystems/quint"]
            .as_str()
            .expect("package.json pins @informalsystems/quint")
            .to_owned()
    });

    &PINNED
}

fn installed_version(quint: &OsStr) -> Option<String> {
    let output = Command::new(quint)
        .arg("--version")
        .stdin(Stdio::null())
        .output()
        .ok()?;

    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).trim().to_owned())
}

// Cache only successful checks so installation can recover from a failure.
fn check_pinned_version(command: &OsStr) -> Result<(), QuintError> {
    static MATCHED: OnceLock<()> = OnceLock::new();

    if MATCHED.get().is_some() {
        return Ok(());
    }

    let pinned = pinned_version();

    match installed_version(command) {
        Some(found) if found == pinned => {
            let _ = MATCHED.set(());
            Ok(())
        }
        Some(found) => Err(QuintError::VersionMismatch {
            command: command.to_string_lossy().into_owned(),
            found,
            pinned,
        }),
        None => Err(QuintError::NoQuint {
            command: command.to_string_lossy().into_owned(),
            pinned,
        }),
    }
}

fn copy_files(source: &Path, destination: &Path) -> io::Result<()> {
    for entry in fs::read_dir(source)? {
        let entry = entry?;

        if entry.file_type()?.is_file() {
            fs::copy(entry.path(), destination.join(entry.file_name()))?;
        }
    }

    Ok(())
}

/// A Quint module replaying a trace, alongside the source lines each step was
/// rendered to, so that a rejection can be attributed back to a [`Step`].
struct RenderedModule {
    source: String,
    step_lines: Vec<usize>,
    complete_line: usize,
}

impl RenderedModule {
    fn failure(&self, output: &Output) -> Box<VerificationFailure> {
        Box::new(VerificationFailure {
            generated_source: self.source.clone(),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        })
    }
}

fn render(trace: &Trace) -> RenderedModule {
    render_with_statement(trace, None)
}

fn render_with_statement(
    trace: &Trace,
    statement: Option<&crate::TransactionStatement>,
) -> RenderedModule {
    let mut lines = vec![
        format!("module {MODULE_NAME} {{"),
        format!("  import {SPEC_MODULE}.* from \"./{SPEC_MODULE}\""),
        String::new(),
    ];
    let initial = if let Some(expected) = statement {
        lines.push(format!(
            "  pure val expected: TransactionStatement = {}",
            transaction_literal(expected)
        ));
        "new_transaction(expected.input_tokens.foldl(List(), (owners, t) => owners.append(t.owner)), expected.signers)"
    } else {
        "new_tx"
    };
    lines.extend([
        format!("  action init = {{ state' = {initial} }}"),
        String::new(),
        format!("  run {RUN_NAME} = init"),
    ]);

    let mut step_lines = Vec::with_capacity(trace.0.len());

    for step in &trace.0 {
        step_lines.push(lines.len() + 1);
        lines.push(format!("    .then({})", Qnt(step)));
    }

    let complete_line = lines.len() + 1;
    lines.push(format!(
        "    .then({})",
        if statement.is_some() {
            "verify_transaction(expected)"
        } else {
            "execution_complete"
        }
    ));
    lines.push("}".to_owned());

    RenderedModule {
        source: lines.join("\n") + "\n",
        step_lines,
        complete_line,
    }
}

enum Rejection {
    Step(usize),
    Incomplete,
}

/// Attribute a Quint test failure to a step of the replayed trace.
///
/// `QNT513` points at the `.then(..)` whose action was not enabled, while
/// `QNT511` means the chain ran to the end and only the completion check was
/// left unsatisfied.
fn diagnose(failure: &VerificationFailure, module: &RenderedModule) -> Option<Rejection> {
    let mut lines = failure
        .stdout
        .lines()
        .chain(failure.stderr.lines())
        .skip_while(|line| !line.contains("Error [QNT51"));

    let code = lines.next()?;

    if code.contains("Error [QNT511]") {
        return Some(Rejection::Incomplete);
    }

    let location = lines
        .take(4)
        .find_map(|line| source_line(line.trim().strip_prefix("at ")?))?;

    if location == module.complete_line {
        return Some(Rejection::Incomplete);
    }

    module
        .step_lines
        .iter()
        .position(|line| *line == location)
        .map(Rejection::Step)
}

fn source_line(location: &str) -> Option<usize> {
    let mut fields = location.rsplit(':');
    let _column = fields.next()?;

    fields.next()?.parse().ok()
}

/// Renders `T` as the Quint literal the specification expects.
struct Qnt<T>(T);

/// The transaction literal used by the Quint verifier and Lean projection checks.
pub fn transaction_literal(statement: &crate::TransactionStatement) -> String {
    Qnt(statement).to_string()
}

impl fmt::Display for Qnt<&crate::TransactionStatement> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let statement = self.0;
        let methods = |hashes: &[crate::MethodHash]| {
            hashes
                .iter()
                .map(|hash| Qnt(hash).to_string())
                .collect::<Vec<_>>()
                .join(", ")
        };
        let inputs = statement
            .inputs
            .iter()
            .map(|input| {
                format!(
                    "{{ storage: {}, methods: List({}) }}",
                    Qnt(&input.storage),
                    methods(&input.methods)
                )
            })
            .collect::<Vec<_>>()
            .join(", ");
        let outputs = statement
            .outputs
            .iter()
            .map(|output| {
                format!(
                    "{{ utxo: {}, storage: {}, methods: List({}) }}",
                    output.utxo,
                    Qnt(&output.storage),
                    methods(&output.methods)
                )
            })
            .collect::<Vec<_>>()
            .join(", ");
        let input_tokens = statement
            .input_tokens
            .iter()
            .map(|t| format!("{{ owner: {}, storage: {} }}", t.owner, Qnt(&t.storage)))
            .collect::<Vec<_>>()
            .join(", ");
        let output_tokens = statement
            .output_tokens
            .iter()
            .map(|t| {
                format!(
                    "{{ token: {}, owner: {}, storage: {} }}",
                    t.token,
                    t.owner,
                    Qnt(&t.storage)
                )
            })
            .collect::<Vec<_>>()
            .join(", ");
        let signers = statement
            .signers
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>()
            .join(", ");
        let entry = &statement.entry;
        write!(
            f,
            "{{ inputs: List({inputs}), input_tokens: List({input_tokens}), \
             outputs: List({outputs}), output_tokens: List({output_tokens}), \
             entry: {{ resource_ids: List({}), script: {}, arguments: {} }}, signers: Set({signers}) }}",
            entry.resource_ids.map(|index| index.to_string()).join(", "),
            Qnt(&entry.script),
            Qnt(&entry.arguments)
        )
    }
}

const FIELD_HALF: u64 = (FIELD_MODULUS - 1) / 2;

fn centered_word(word: u64) -> i64 {
    if word >= FIELD_MODULUS {
        // Preserve rejection of malformed Rust traces: never reduce an invalid
        // word modulo p. This out-of-domain sentinel still fits Quint's i64.
        (FIELD_HALF + 1) as i64
    } else if word > FIELD_HALF {
        -((FIELD_MODULUS - word) as i64)
    } else {
        word as i64
    }
}

impl fmt::Display for Qnt<&StarstreamValue> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("List(")?;

        for (index, word) in self.0.0.iter().copied().enumerate() {
            if index > 0 {
                f.write_str(", ")?;
            }
            write!(f, "{}", centered_word(word))?;
        }

        f.write_str(")")
    }
}

impl fmt::Display for Qnt<&bool> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl fmt::Display for Qnt<&ResourceHandle> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0.0)
    }
}

impl fmt::Display for Qnt<&MethodHash> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "\"{}\"", self.0.to_hex())
    }
}

impl<T> fmt::Display for Qnt<&Out<T>>
where
    for<'a> Qnt<&'a T>: fmt::Display,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{{ value: {} }}", Qnt(&self.0.0))
    }
}

impl fmt::Display for Qnt<&ResourceArguments> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let args = self.0;
        let lanes = (0..4)
            .map(|i| format!("{{kind: {}, handle: {}}}", args.kind(i), args.handles[i]))
            .collect::<Vec<_>>()
            .join(", ");
        write!(f, "List({lanes})")
    }
}

impl fmt::Display for Qnt<&Step> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            Step::CallCoordinator {
                resources,
                script,
                arguments,
            } => {
                if *resources == ResourceArguments::EMPTY {
                    write!(f, "call_coordinator({}, {})", Qnt(script), Qnt(arguments))
                } else {
                    write!(
                        f,
                        "call_coordinator_resources({}, {}, {})",
                        Qnt(script),
                        Qnt(arguments),
                        Qnt(resources)
                    )
                }
            }
            Step::BeginExecution {
                resource_ids,
                script,
                arguments,
            } => {
                if *resource_ids == [0; 4] {
                    write!(f, "begin_execution({}, {})", Qnt(script), Qnt(arguments))
                } else {
                    write!(
                        f,
                        "begin_execution_resources({}, {}, List({}))",
                        Qnt(script),
                        Qnt(arguments),
                        resource_ids.map(|id| id.to_string()).join(", ")
                    )
                }
            }
            Step::SetStorage { kind, storage, .. } => match kind {
                crate::StorageKind::Utxo => {
                    write!(f, "set_storage({})", Qnt(storage))
                }
                crate::StorageKind::Token { token_type_id } => {
                    write!(f, "set_token_storage({}, {})", Qnt(storage), token_type_id)
                }
            },
            Step::PreloadMethod { method } => write!(f, "preload_method({})", Qnt(method)),
            Step::GetTokenStorage {
                token_type_id,
                storage,
            } => {
                write!(f, "get_token_storage({}, {})", token_type_id, Qnt(storage))
            }
            Step::GetStorage { storage } => write!(f, "get_storage({})", Qnt(storage)),
            Step::SkipConsumed => f.write_str("skip_consumed"),
            Step::ReadAbi { method } => write!(f, "read_abi({})", Qnt(method)),
            Step::FinishTransaction => f.write_str("finish_transaction"),
            Step::FinalizeCoordinator => f.write_str("finalize_coordinator"),
            Step::Mint {
                constructor,
                arguments,
            } => write!(f, "mint({}, {})", Qnt(constructor), Qnt(arguments)),
            Step::EnterMint {
                constructor,
                arguments,
                token_type_id,
            } => write!(
                f,
                "enter_mint({}, {}, {})",
                Qnt(constructor),
                Qnt(arguments),
                token_type_id
            ),
            Step::NewUtxo {
                constructor,
                arguments,
            } => write!(f, "new_utxo({}, {})", Qnt(constructor), Qnt(arguments)),
            Step::ReceiveNewResourceHandle { resource } => {
                write!(f, "receive_new_resource_handle({})", Qnt(resource))
            }
            Step::EnterConstructor {
                constructor,
                arguments,
            } => write!(
                f,
                "enter_constructor({}, {})",
                Qnt(constructor),
                Qnt(arguments)
            ),
            Step::HasMethod {
                resource,
                method,
                present,
            } => write!(
                f,
                "has_method({}, {}, {})",
                Qnt(resource),
                Qnt(method),
                Qnt(present)
            ),
            Step::Upcast { source, result } => {
                write!(f, "upcast({}, {})", Qnt(source), Qnt(&result.0))
            }
            Step::Attach { token, destination } => {
                write!(f, "attach({}, {})", Qnt(token), Qnt(destination))
            }
            Step::EnterAttach {
                destination,
                token_type_id,
            } => write!(f, "enter_attach({}, {})", Qnt(destination), token_type_id),
            Step::YieldBegin => f.write_str("yield_begin"),
            Step::RegisterMethod { method } => write!(f, "register_method({})", Qnt(method)),
            Step::Return { result } => write!(f, "return({})", Qnt(result)),
            Step::CallMethod {
                resource,
                method,
                arguments,
            } => write!(
                f,
                "call_method({}, {}, {})",
                Qnt(resource),
                Qnt(method),
                Qnt(arguments)
            ),
            Step::ReceiveCallResult { result } => {
                write!(f, "receive_call_result({})", Qnt(result))
            }
            Step::EnterCall {
                resources,
                method,
                arguments,
            } => {
                if *resources == ResourceArguments::EMPTY {
                    write!(f, "enter_call({}, {})", Qnt(method), Qnt(arguments))
                } else {
                    write!(
                        f,
                        "enter_call_resources({}, {}, {})",
                        Qnt(method),
                        Qnt(arguments),
                        Qnt(resources)
                    )
                }
            }
            Step::PushEffectHandlerFrame { frame_id } => {
                write!(f, "push_effect_handler_frame({frame_id})")
            }
            Step::AddEffectHandler { effect } => {
                write!(f, "add_effect_handler({})", Qnt(effect))
            }
            Step::AssertSignedBy { key } => write!(f, "assert_signed_by({key})"),
            Step::PopEffectHandlerFrame => f.write_str("pop_effect_handler_frame"),
            Step::SkipEffectHandler => f.write_str("skip_effect_handler"),
            Step::RaiseEffect { effect, arguments } => {
                write!(f, "raise_effect({}, {})", Qnt(effect), Qnt(arguments))
            }
            Step::EnterEffectHandler {
                frame_id,
                effect,
                arguments,
            } => write!(
                f,
                "enter_effect_handler({frame_id}, {}, {})",
                Qnt(effect),
                Qnt(arguments)
            ),
            Step::ExitEffectHandler { result } => {
                write!(f, "exit_effect_handler({})", Qnt(result))
            }
            Step::ResumeEffect { result } => {
                write!(f, "resume_effect({})", Qnt(result))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use Step::*;

    use super::*;
    use crate::trace::{MethodHash, ResourceArguments, ResourceHandle, StarstreamValue};

    #[test]
    fn opaque_roots_use_canonical_centered_words() {
        let root = StarstreamValue([0, FIELD_HALF, FIELD_HALF + 1, FIELD_MODULUS - 1]);
        assert_eq!(
            Qnt(&root).to_string(),
            "List(0, 9223372036854775778, -9223372036854775778, -1)"
        );
        for word in [0, 1, FIELD_HALF, FIELD_HALF + 1, FIELD_MODULUS - 1] {
            let centered = centered_word(word);
            let restored = if centered < 0 {
                i128::from(centered) + i128::from(FIELD_MODULUS)
            } else {
                i128::from(centered)
            };
            assert_eq!(restored, i128::from(word));
        }
        for invalid in [FIELD_MODULUS, u64::MAX] {
            assert!(centered_word(invalid) > FIELD_HALF as i64);
        }
    }

    // Middleware smoke tests: one accepted trace and one rejected trace ensure
    // the Rust-to-Quint translation, CLI invocation, and error mapping work.
    const ENTRY: crate::EntryCall = crate::EntryCall {
        resource_ids: [0; 4],
        script: MethodHash([7; 8]),
        arguments: StarstreamValue::UNIT_VALUE,
    };

    #[test]
    #[ignore = "requires Quint; run `npm test` in starstream-interleaving-spec"]
    fn replays_a_utxo_constructor() {
        let trace = Trace::with_entry(
            &ENTRY,
            ResourceArguments::EMPTY,
            [
                NewUtxo {
                    constructor: MethodHash([2; 8]),
                    arguments: vec![0, 1, 2, 3].into(),
                },
                EnterConstructor {
                    constructor: MethodHash([2; 8]),
                    arguments: vec![0, 1, 2, 3].into(),
                },
                RegisterMethod {
                    method: MethodHash([1, 0, 1, 0, 1, 0, 1, 0]),
                },
                Return {
                    result: StarstreamValue::UNIT_VALUE.into(),
                },
                ReceiveNewResourceHandle {
                    resource: ResourceHandle(0).into(),
                },
                Return {
                    result: StarstreamValue::UNIT_VALUE.into(),
                },
            ],
        );

        QuintVerifier::new()
            .unwrap()
            .verify(&trace)
            .unwrap_or_else(|error| panic!("{error}"));
    }

    #[test]
    #[ignore = "requires Quint; run `npm test` in starstream-interleaving-spec"]
    fn rejects_a_return_without_entering_constructor() {
        let trace = Trace::with_entry(
            &ENTRY,
            ResourceArguments::EMPTY,
            [
                NewUtxo {
                    constructor: MethodHash([2; 8]),
                    arguments: vec![0, 1, 2, 3].into(),
                },
                Return {
                    result: StarstreamValue::UNIT_VALUE.into(),
                },
            ],
        );

        let error = QuintVerifier::new().unwrap().verify(&trace).unwrap_err();

        assert!(
            matches!(error, QuintError::RejectedStep { index: 3, .. }),
            "{error}"
        );
    }
}
