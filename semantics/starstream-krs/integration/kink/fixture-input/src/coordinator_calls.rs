//! Typed observation transport for interleaved and per-instance coordinator traces.

use crate::Request;
use k::builtin::{Bool, Bytes, KSequence, List, bytes, string};

k::sorts! { ScriptExport; TraceStep; TraceInstance; TraceRun; }

#[k::constructors(sort = ScriptExport, result = k::KResult, internal)]
pub enum Export {
    #[k::syntax("#traceScriptExport({module}, {export})")]
    Script {
        module: string::String,
        export: string::String,
    },
}

#[k::constructors(sort = TraceStep, result = k::KResult, internal)]
pub enum Boundary {
    #[k::syntax("#traceCoordinatorCall({target}, {value})")]
    Call { target: ScriptExport, value: Bytes },
    #[k::syntax("#traceCoordinatorEnter({target}, {value})")]
    Enter { target: ScriptExport, value: Bytes },
    #[k::syntax("#traceCoordinatorReturn({value})")]
    Return { value: Bytes },
    #[k::syntax("#traceCoordinatorReceive({value})")]
    Receive { value: Bytes },
    #[k::syntax("#traceCoordinatorRaise({effect}, {value})")]
    RaiseEffect { effect: Bytes, value: Bytes },
    #[k::syntax("#traceCoordinatorEnterEffect({effect}, {value})")]
    EnterHandler { effect: Bytes, value: Bytes },
    #[k::syntax("#traceCoordinatorExitEffect({handled}, {value})")]
    ExitHandler { handled: Bool, value: Bytes },
    #[k::syntax("#traceCoordinatorResumeEffect({value})")]
    ResumeEffect { value: Bytes },
}

#[k::constructors(sort = TraceInstance, result = k::KResult, internal)]
pub enum InstanceTrace {
    #[k::syntax("#traceCoordinatorInstance({events})")]
    Instance { events: List<TraceStep> },
}

#[k::constructors(sort = TraceRun, result = k::KResult, internal)]
pub enum ObservedRun {
    #[k::syntax("#traceCoordinatorRun({events}, {instances})")]
    Run {
        events: List<TraceStep>,
        instances: List<TraceInstance>,
    },
}

#[k::configuration]
pub struct CoordinatorCalls {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: Request,
    #[k::cell]
    pub source: Bytes,
    #[k::cell(name = "entryPath")]
    pub entry_path: string::String,
    #[k::cell(name = "fixturePaths")]
    pub fixture_paths: List<string::String>,
    #[k::cell(name = "fixtureSources")]
    pub fixture_sources: List<Bytes>,
    #[k::cell]
    pub workspace: Bool,
    #[k::cell]
    pub runs: List<TraceRun>,
}

impl CoordinatorCalls {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "ENTRY_PATH", default = "main.star")] entry_path: string::String,
        #[k::config_var(name = "FIXTURE_PATHS", default = [])] fixture_paths: List<string::String>,
        #[k::config_var(name = "FIXTURE_SOURCES", default = [])] fixture_sources: List<Bytes>,
        #[k::config_var(name = "WORKSPACE", default = true)] workspace: Bool,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            entry_path,
            fixture_paths,
            fixture_sources,
            workspace,
            runs: [],
        }
    }
}
