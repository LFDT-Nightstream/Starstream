//! Input and observations for one script invocation across the tracing boundary.

use k::builtin::{Bool, Bytes, KSequence, bytes, string};

k::sorts! { InvocationRequest; }

#[k::constructors(sort = InvocationRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("observe-invocation")]
    Observe(),
}

#[k::configuration]
pub struct TracingInvocation {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub operation: InvocationRequest,
    #[k::cell]
    pub source: Bytes,
    #[k::cell(name = "entryPath")]
    pub entry_path: string::String,
    #[k::cell]
    pub script: string::String,
    #[k::cell]
    pub failure: string::String,
    #[k::cell(name = "traceCompleted")]
    pub trace_completed: Bool,
    #[k::cell(name = "nativeCause")]
    pub native_cause: string::String,
}

impl TracingInvocation {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] operation: InvocationRequest,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "ENTRY_PATH", default = "main.star")] entry_path: string::String,
        #[k::config_var(name = "SCRIPT", default = "main")] script: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            operation,
            source,
            entry_path,
            script,
            failure: "",
            trace_completed: false,
            native_cause: "",
        }
    }
}
