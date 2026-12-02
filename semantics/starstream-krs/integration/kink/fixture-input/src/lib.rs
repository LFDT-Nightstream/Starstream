//! Typed fixture transport for native Starstream compiler and runtime observers.

use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes, string};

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

#[k::end(finished)]
pub fn input_bound(
    k::cells! {
        diagnostic: k::configuration::Cell(""),
        ..
    }: Input,
) {
}
