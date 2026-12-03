//! Typed fixture transport for native Starstream compiler and runtime observers.

#[cfg(not(any(
    fixture_mode = "source_graph",
    fixture_mode = "checked_graph",
    fixture_mode = "transaction",
    fixture_mode = "tracing_invocation",
    fixture_mode = "effect_scope_walk",
    fixture_mode = "effect_values",
    fixture_mode = "coordinator_calls",
    fixture_mode = "token_replay",
    fixture_mode = "loaded_token_replay",
    fixture_mode = "loaded_token_transfer",
    fixture_mode = "mixed_token_replay",
    fixture_mode = "token_callbacks",
    fixture_mode = "signer_binding",
    fixture_mode = "constructor_identity",
    fixture_mode = "token_finalization",
    fixture_mode = "signer_token_statement",
    fixture_mode = "token_bindings",
    fixture_mode = "input_setter_kinds",
    fixture_mode = "checker_snapshot",
    fixture_mode = "module_diagnostics"
)))]
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes, string};

#[cfg(fixture_mode = "effect_scope_walk")]
mod effect_scope_walk;
#[cfg(fixture_mode = "effect_values")]
mod effect_values;
#[cfg(fixture_mode = "coordinator_calls")]
mod coordinator_calls;
#[cfg(fixture_mode = "checker_snapshot")]
mod checker_snapshot;
#[cfg(fixture_mode = "checked_graph")]
mod checked_graph;
#[cfg(fixture_mode = "input_setter_kinds")]
mod input_setter_kinds;
#[cfg(fixture_mode = "loaded_token_replay")]
mod loaded_token_replay;
#[cfg(fixture_mode = "loaded_token_transfer")]
mod loaded_token_transfer;
#[cfg(fixture_mode = "mixed_token_replay")]
mod mixed_token_replay;
#[cfg(fixture_mode = "constructor_identity")]
mod constructor_identity;
#[cfg(fixture_mode = "signer_binding")]
mod signer_binding;
#[cfg(fixture_mode = "signer_token_statement")]
mod signer_token_statement;
#[cfg(fixture_mode = "source_graph")]
mod source_graph;
#[cfg(fixture_mode = "module_diagnostics")]
mod module_diagnostics;
#[cfg(fixture_mode = "token_bindings")]
mod token_bindings;
#[cfg(fixture_mode = "token_callbacks")]
mod token_callbacks;
#[cfg(fixture_mode = "token_finalization")]
mod token_finalization;
#[cfg(any(
    fixture_mode = "token_replay",
    fixture_mode = "mixed_token_replay",
    fixture_mode = "signer_token_statement"
))]
mod token_replay;
#[cfg(fixture_mode = "tracing_invocation")]
mod tracing_invocation;
#[cfg(fixture_mode = "transaction")]
mod transaction;

k::sorts! { Request: k::KItem; }

#[k::constructors(sort = Request, result = k::KResult)]
pub enum Operation {
    #[k::syntax("compile")]
    Compile(),
    #[k::syntax("run-test")]
    RunTest(),
    #[k::syntax("resolve-modules")]
    ResolveModules(),
}

#[cfg(not(any(
    fixture_mode = "source_graph",
    fixture_mode = "checked_graph",
    fixture_mode = "transaction",
    fixture_mode = "tracing_invocation",
    fixture_mode = "effect_scope_walk",
    fixture_mode = "effect_values",
    fixture_mode = "coordinator_calls",
    fixture_mode = "token_replay",
    fixture_mode = "loaded_token_replay",
    fixture_mode = "loaded_token_transfer",
    fixture_mode = "mixed_token_replay",
    fixture_mode = "token_callbacks",
    fixture_mode = "signer_binding",
    fixture_mode = "constructor_identity",
    fixture_mode = "token_finalization",
    fixture_mode = "signer_token_statement",
    fixture_mode = "token_bindings",
    fixture_mode = "input_setter_kinds",
    fixture_mode = "checker_snapshot",
    fixture_mode = "module_diagnostics"
)))]
#[k::configuration]
pub struct Input {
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
    #[k::cell(name = "needsSha256lib")]
    pub needs_sha256lib: Bool,
    #[k::cell(name = "testName")]
    pub test_name: string::String,
    #[k::cell(name = "testSuite")]
    pub test_suite: string::String,
    #[k::cell(name = "fixtureArguments")]
    pub fixture_arguments: List<Int>,
    #[k::cell]
    pub diagnostic: string::String,
}

#[cfg(not(any(
    fixture_mode = "source_graph",
    fixture_mode = "checked_graph",
    fixture_mode = "transaction",
    fixture_mode = "tracing_invocation",
    fixture_mode = "effect_scope_walk",
    fixture_mode = "effect_values",
    fixture_mode = "coordinator_calls",
    fixture_mode = "token_replay",
    fixture_mode = "loaded_token_replay",
    fixture_mode = "loaded_token_transfer",
    fixture_mode = "mixed_token_replay",
    fixture_mode = "token_callbacks",
    fixture_mode = "signer_binding",
    fixture_mode = "constructor_identity",
    fixture_mode = "token_finalization",
    fixture_mode = "signer_token_statement",
    fixture_mode = "token_bindings",
    fixture_mode = "input_setter_kinds",
    fixture_mode = "checker_snapshot",
    fixture_mode = "module_diagnostics"
)))]
impl Input {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "ENTRY_PATH", default = "main.star")] entry_path: string::String,
        #[k::config_var(name = "FIXTURE_PATHS", default = [])] fixture_paths: List<string::String>,
        #[k::config_var(name = "FIXTURE_SOURCES", default = [])] fixture_sources: List<Bytes>,
        #[k::config_var(name = "WORKSPACE", default = false)] workspace: Bool,
        #[k::config_var(name = "NEEDS_SHA256LIB", default = false)] needs_sha256lib: Bool,
        #[k::config_var(name = "TEST_NAME", default = "")] test_name: string::String,
        #[k::config_var(name = "TEST_SUITE", default = "")] test_suite: string::String,
        #[k::config_var(name = "FIXTURE_ARGUMENTS", default = [])] fixture_arguments: List<Int>,
    ) -> Self {
        Self {
            k: k::k![],
            operation: pgm,
            source,
            entry_path,
            fixture_paths,
            fixture_sources,
            workspace,
            needs_sha256lib,
            test_name,
            test_suite,
            fixture_arguments,
            diagnostic: "",
        }
    }
}

#[cfg(not(any(
    fixture_mode = "source_graph",
    fixture_mode = "checked_graph",
    fixture_mode = "transaction",
    fixture_mode = "tracing_invocation",
    fixture_mode = "token_replay",
    fixture_mode = "loaded_token_replay",
    fixture_mode = "loaded_token_transfer",
    fixture_mode = "mixed_token_replay",
    fixture_mode = "token_callbacks",
    fixture_mode = "signer_binding",
    fixture_mode = "constructor_identity",
    fixture_mode = "token_finalization",
    fixture_mode = "signer_token_statement",
    fixture_mode = "token_bindings",
    fixture_mode = "input_setter_kinds",
    fixture_mode = "checker_snapshot",
    fixture_mode = "module_diagnostics",
    fixture_mode = "effect_scope_walk",
    fixture_mode = "effect_values",
    fixture_mode = "coordinator_calls"
)))]
#[k::end(refused)]
#[k::requires(string::ne(reason, ""))]
pub fn compiler_diagnostic(
    reason: k::Term<string::String>,
    k::cells! {
        diagnostic: k::configuration::Cell(reason),
        ..
    }: Input,
) -> k::Term<string::String> {
    reason
}

#[cfg(not(any(
    fixture_mode = "source_graph",
    fixture_mode = "checked_graph",
    fixture_mode = "transaction",
    fixture_mode = "tracing_invocation",
    fixture_mode = "token_replay",
    fixture_mode = "loaded_token_replay",
    fixture_mode = "loaded_token_transfer",
    fixture_mode = "mixed_token_replay",
    fixture_mode = "token_callbacks",
    fixture_mode = "signer_binding",
    fixture_mode = "constructor_identity",
    fixture_mode = "token_finalization",
    fixture_mode = "signer_token_statement",
    fixture_mode = "token_bindings",
    fixture_mode = "input_setter_kinds",
    fixture_mode = "checker_snapshot",
    fixture_mode = "module_diagnostics",
    fixture_mode = "effect_scope_walk",
    fixture_mode = "effect_values",
    fixture_mode = "coordinator_calls"
)))]
#[k::end(finished)]
pub fn input_bound(
    k::cells! {
        diagnostic: k::configuration::Cell(""),
        ..
    }: Input,
) {
}
