//! Input and observation schema for a comparison of two source loaders.

use crate::Request;
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, bytes, map, string};

k::sorts! { ModuleSummary; ModuleDiagnostic; ImportSite; }

#[k::constructors(sort = ModuleSummary, result = k::KResult, internal)]
pub enum Summary {
    #[k::syntax("#moduleSummary({declares_contract}, {imports})")]
    Module {
        declares_contract: Bool,
        imports: List<string::String>,
    },
    #[k::syntax("#wasmModuleSummary({bytes})")]
    Wasm { bytes: Bytes },
}

#[k::constructors(sort = ImportSite, result = k::KResult, internal)]
pub enum DiagnosticSite {
    #[k::syntax("#rootModuleSite")]
    Root(),
    #[k::syntax("#importingModule({index})")]
    Import { index: Int },
}

#[k::constructors(sort = ModuleDiagnostic, result = k::KResult, internal)]
pub enum Diagnostic {
    #[k::syntax("#readModuleFailed({path}, {site})")]
    Read { path: string::String, site: ImportSite },
    #[k::syntax("#unknownModuleExtension({path}, {site})")]
    UnknownExtension { path: string::String, site: ImportSite },
    #[k::syntax("#nonRelativeModuleImport({path}, {importer})")]
    NonRelative { path: string::String, importer: Int },
    #[k::syntax("#moduleImportCycle({chain})")]
    Cycle { chain: List<string::String> },
    #[k::syntax("#parseModuleFailed({path})")]
    Parse { path: string::String },
}

#[k::configuration]
pub struct SourceGraphInput {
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
    pub modules: Map<string::String, ModuleSummary>,
    #[k::cell]
    pub entries: List<string::String>,
    #[k::cell(name = "topologicalOrder")]
    pub topological_order: List<string::String>,
    #[k::cell(name = "reachableFromEntry")]
    pub reachable_from_entry: List<string::String>,
    #[k::cell]
    pub diagnostics: List<ModuleDiagnostic>,
}

impl SourceGraphInput {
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
            modules: map::empty(),
            entries: [],
            topological_order: [],
            reachable_from_entry: [],
            diagnostics: [],
        }
    }
}

