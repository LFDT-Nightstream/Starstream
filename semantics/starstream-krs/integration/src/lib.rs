//! Typed execution and UTXO lifecycles for Starstream.

#[cfg(starstream_mode = "check")]
pub mod check;
pub use starstream_interpret::{image, integer};
#[cfg(not(starstream_mode = "check"))]
pub use starstream_interpret::runtime;
#[cfg(not(starstream_mode = "typed_runtime"))]
pub mod source;
#[cfg(not(starstream_mode = "check"))]
pub mod testing;
#[cfg(starstream_mode = "typed_runtime")]
pub mod typed_input;

#[cfg(starstream_mode = "check")]
pub use check::Machine;
#[cfg(not(starstream_mode = "check"))]
use image::Image;
#[cfg(not(starstream_mode = "check"))]
use self::input::RuntimeInput;
#[cfg(starstream_mode = "typed_runtime")]
use self::typed_input as input;
#[cfg(all(not(starstream_mode = "typed_runtime"), not(starstream_mode = "check")))]
use self::source as input;
use k::builtin::string;
#[cfg(not(starstream_mode = "check"))]
use k::builtin::{Bool, Bytes, Int, List, Map, bytes, map};
#[cfg(not(starstream_mode = "check"))]
use starstream_interpret::guest::{Guest, Host, Resources, Trace};
#[cfg(not(starstream_mode = "check"))]
use starstream_interpret::host::{self, HostReply};
#[cfg(not(starstream_mode = "check"))]
use testing::driver::{self, Action, Saved};

#[cfg(not(starstream_mode = "check"))]
#[k::cell]
pub struct Driver {
    /// Fixture transport for the paired native implementation.
    #[k::cell(name = "referenceSource")]
    pub reference_source: Bytes,
    #[k::cell]
    pub pending: List<Action>,
    #[k::cell(name = "hostReplies")]
    pub host_replies: List<HostReply>,
    #[k::cell]
    pub handles: Map<string::String, Int>,
    #[k::cell]
    pub snapshots: Map<string::String, Saved>,
}

#[cfg(not(starstream_mode = "check"))]
#[k::configuration]
pub struct Machine {
    #[k::cell(nested)]
    pub guest: Guest,
    #[k::cell(nested)]
    pub driver: Driver,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub observations: List<string::String>,
}

#[cfg(not(starstream_mode = "check"))]
impl Machine {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: RuntimeInput,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] check_overflows: Bool,
        #[k::config_var(name = "ACTIONS", default = [])] actions: List<Action>,
        #[k::config_var(name = "HOST_REPLIES", default = [])] host_replies: List<HostReply>,
        // KINK sends the source fixture to the native implementation. Execution
        // here starts from the independently supplied resolved image.
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
    ) -> Self {
        Self {
            guest: Guest {
                effect_scopes: [],
                live_places: map::empty(),
                next_place: 0,
                k: k::k![input::Start::Load(pgm), driver::Control::Dispatch()],
                image: Image::Functions(
                    image::Entries::End(),
                    image::Entries::End(),
                    image::Image::End(),
                ),
                checked: check_overflows,
                host: Host { host_status: host::Status::Idle(), next_request_id: 0 },
                trace: Trace { next_call_instance: 0, instance_events: [], application_events: [] },
                resources: Resources {
                    instances: map::empty(),
                    next_identity: 0,
                    tokens: map::empty(),
                    next_token_index: 0,
                },
            },
            driver: Driver {
                reference_source: source,
                pending: actions,
                host_replies,
                handles: map::empty(),
                snapshots: map::empty(),
            },
            outcome: "running",
            observations: [],
        }
    }
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed") || string::eq(outcome, "trap"))]
pub fn completed(
    outcome: k::Term<string::String>,
    k::cells! {
        outcome: k::configuration::Cell(outcome),
        ..
    }: Machine,
) {
}

#[k::end(refused)]
#[k::requires(string::ne(outcome, "running") && string::ne(outcome, "completed") && string::ne(outcome, "trap"))]
pub fn source_rejected(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: Machine,
) -> k::Term<string::String> {
    outcome
}
