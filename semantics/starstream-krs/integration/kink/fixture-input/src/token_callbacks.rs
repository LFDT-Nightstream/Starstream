//! Paired source input and ordered event observations for test and script exports.

use k::builtin::{Bytes, Int, KSequence, List, bytes, string};

k::sorts! { CallbackEvent; EventInvocation: k::KItem; }

#[k::constructors(sort = EventInvocation, result = k::KResult)]
pub enum Invocation {
    #[k::syntax("run-test")]
    RunTest(),
    #[k::syntax("call-script")]
    CallScript(),
}

#[k::constructors(sort = CallbackEvent, result = k::KResult, internal)]
pub enum Observation {
    #[k::syntax("#callbackEvent({name}, {values})")]
    Event {
        name: string::String,
        values: List<Int>,
    },
}

#[k::configuration]
pub struct TokenCallbacks {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: EventInvocation,
    #[k::cell]
    pub source: Bytes,
    #[k::cell(name = "entryPath")]
    pub entry_path: string::String,
    #[k::cell(name = "testName")]
    pub test_name: string::String,
    #[k::cell(name = "scriptName")]
    pub script_name: string::String,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub events: List<CallbackEvent>,
}

impl TokenCallbacks {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: EventInvocation,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "ENTRY_PATH", default = "main.star")] entry_path: string::String,
        #[k::config_var(name = "TEST_NAME", default = "")] test_name: string::String,
        #[k::config_var(name = "SCRIPT_NAME", default = "")] script_name: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            entry_path,
            test_name,
            script_name,
            outcome: "",
            events: [],
        }
    }
}
