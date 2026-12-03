//! Transport and projected observations for the checked graph handoff.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, List, bytes, string};

k::sorts! {
    CheckedLink;
    CheckedInitializer;
}

#[k::constructors(sort = CheckedLink, result = k::KResult, internal)]
pub enum Binding {
    #[k::syntax(
        "#checkedLink({importer}, {local}, {module}, {kind}, {name}, {parameters}, {result}, {capabilities})"
    )]
    Link {
        importer: string::String,
        local: string::String,
        module: string::String,
        kind: string::String,
        name: string::String,
        parameters: List<string::String>,
        result: string::String,
        capabilities: List<string::String>,
    },
}

#[k::constructors(sort = CheckedInitializer, result = k::KResult, internal)]
pub enum Expression {
    #[k::syntax("#absentInitializer")]
    Absent(),
    #[k::syntax("#projectedBinary({op}, {ty}, {left}, {right})")]
    Binary {
        op: string::String,
        ty: string::String,
        left: CheckedInitializer,
        right: CheckedInitializer,
    },
    #[k::syntax("#projectedCall({module}, {kind}, {name}, {ty}, {arguments})")]
    Call {
        module: string::String,
        kind: string::String,
        name: string::String,
        ty: string::String,
        arguments: List<CheckedInitializer>,
    },
    #[k::syntax("#projectedReference({name}, {ty})")]
    Reference {
        name: string::String,
        ty: string::String,
    },
    #[k::syntax("#projectedInteger({value}, {ty})")]
    Integer { value: Int, ty: string::String },
}

#[k::configuration]
pub struct CheckedGraphInput {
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
    pub outcome: string::String,
    #[k::cell]
    pub diagnostics: List<string::String>,
    #[k::cell]
    pub entries: List<string::String>,
    #[k::cell]
    pub links: List<CheckedLink>,
    #[k::cell]
    pub initializer: CheckedInitializer,
}

impl CheckedGraphInput {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: Request,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "ENTRY_PATH", default = "main.star")] entry_path: string::String,
        #[k::config_var(name = "FIXTURE_PATHS", default = [])] fixture_paths: List<string::String>,
        #[k::config_var(name = "FIXTURE_SOURCES", default = [])] fixture_sources: List<Bytes>,
        #[k::config_var(name = "WORKSPACE", default = false)] workspace: Bool,
    ) -> Self {
        Self {
            k: k::k![],
            operation: pgm,
            source,
            entry_path,
            fixture_paths,
            fixture_sources,
            workspace,
            outcome: "",
            diagnostics: [],
            entries: [],
            links: [],
            initializer: Expression::Absent(),
        }
    }
}

#[k::end(finished)]
#[k::requires(string::ne(outcome, ""))]
pub fn checked_graph_transport(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: CheckedGraphInput,
) {}
