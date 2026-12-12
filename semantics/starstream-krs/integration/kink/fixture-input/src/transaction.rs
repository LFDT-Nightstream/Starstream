//! Fixture input and projection types for the composed transaction handoff.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, bytes, map, string};

k::sorts! { LoadedInput; GuestObservation; Output; ApplicationEvent; TraceAvailability; CoordinatorCall; Replay; }

#[k::constructors(sort = LoadedInput, result = k::KResult, internal)]
pub enum Input {
    #[k::syntax("#loadedFixtureUtxo({index}, {count})")]
    Loaded { index: Int, count: Int },
}

#[k::constructors(sort = Output, result = k::KResult, internal)]
pub enum TransactionOutput {
    #[k::syntax("#continuedFixtureUtxo({input}, {count}, {methods})")]
    Continued {
        input: Int,
        count: Int,
        methods: List<List<Int>>,
    },
}

#[k::constructors(sort = ApplicationEvent, result = k::KResult, internal)]
pub enum Event {
    #[k::syntax("#fixtureApplicationEvent({abi}, {name}, {amount})")]
    Application {
        abi: string::String,
        name: string::String,
        amount: Int,
    },
}

#[k::constructors(sort = GuestObservation, result = k::KResult, internal)]
pub enum Guest {
    #[k::syntax("#guestObservationPending")]
    Pending(),
    #[k::syntax("#guestObservationReturned({inputs}, {outputs}, {events})")]
    Returned {
        inputs: List<Int>,
        outputs: List<Output>,
        events: List<ApplicationEvent>,
    },
    #[k::syntax("#guestObservationTrapped({buffered_events}, {reloaded_inputs})")]
    Trapped {
        buffered_events: List<ApplicationEvent>,
        reloaded_inputs: List<LoadedInput>,
    },
    #[k::syntax("#guestInputRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::constructors(sort = TraceAvailability, result = k::KResult, internal)]
pub enum Trace {
    #[k::syntax("#traceNotObserved")]
    NotObserved(),
    #[k::syntax("#traceUnavailable({reason})")]
    Unavailable { reason: string::String },
    #[k::syntax("#traceCaptured({instances}, {coordinators}, {utxos}, {calls})")]
    Captured {
        instances: List<List<string::String>>,
        coordinators: List<Int>,
        utxos: List<Int>,
        calls: List<CoordinatorCall>,
    },
}

#[k::constructors(sort = CoordinatorCall, result = k::KResult, internal)]
pub enum Call {
    #[k::syntax("#fixtureCall({argument}, {result})")]
    Call { argument: Int, result: Int },
}

#[k::constructors(sort = Replay, result = k::KResult, internal)]
pub enum ReplayOutcome {
    #[k::syntax("#replayNotAttempted")]
    NotAttempted(),
    #[k::syntax("#replayVerified({removed_finalization_rejected})")]
    Verified { removed_finalization_rejected: Bool },
}

#[k::configuration]
pub struct TransactionFixture {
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
    #[k::cell(name = "fixtureArguments")]
    pub fixture_arguments: List<Int>,
    #[k::cell(name = "fixtureBadExport")]
    pub fixture_bad_export: Bool,
    #[k::cell]
    pub wit: Map<string::String, string::String>,
    #[k::cell(name = "loadedInputs")]
    pub loaded_inputs: List<LoadedInput>,
    #[k::cell]
    pub guest: GuestObservation,
    #[k::cell]
    pub trace: TraceAvailability,
    #[k::cell]
    pub replay: Replay,
}

impl TransactionFixture {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "ENTRY_PATH", default = "main.star")] entry_path: string::String,
        #[k::config_var(name = "FIXTURE_PATHS", default = [])] fixture_paths: List<string::String>,
        #[k::config_var(name = "FIXTURE_SOURCES", default = [])] fixture_sources: List<Bytes>,
        #[k::config_var(name = "WORKSPACE", default = false)] workspace: Bool,
        #[k::config_var(name = "FIXTURE_ARGUMENTS", default = [])] fixture_arguments: List<Int>,
        #[k::config_var(name = "FIXTURE_BAD_EXPORT", default = false)] fixture_bad_export: Bool,
    ) -> Self {
        Self {
            k: k::k![],
            operation: request,
            source,
            entry_path,
            fixture_paths,
            fixture_sources,
            workspace,
            fixture_arguments,
            fixture_bad_export,
            wit: map::empty(),
            loaded_inputs: [],
            guest: Guest::Pending(),
            trace: Trace::NotObserved(),
            replay: ReplayOutcome::NotAttempted(),
        }
    }
}

#[k::end(refused)]
pub fn transport_only(
    k::cells! { guest: k::configuration::Cell(Guest::Pending()), .. }: TransactionFixture,
) -> k::Term<string::String> {
    "transaction handoff responses are supplied by the configured implementations"
}
