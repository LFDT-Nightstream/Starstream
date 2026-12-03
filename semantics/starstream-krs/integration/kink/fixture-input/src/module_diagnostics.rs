//! Typed transport for module-checker diagnostics.

use crate::Request;
use k::builtin::{Bool, Bytes, KSequence, List, bytes, string};

k::sorts! { ModuleCheckerDiagnostic; ModuleCheckerIssue; }

#[k::constructors(sort = ModuleCheckerIssue, result = k::KResult, internal)]
pub enum Issue {
    #[k::syntax("#observedMissingModuleExport({name})")]
    UnknownImportName { name: string::String },
    #[k::syntax("#observedNamespaceAlreadyDefined({name})")]
    NamespaceAlreadyDefined { name: string::String },
    #[k::syntax("#observedTypeAlreadyDefined({name})")]
    TypeAlreadyDefined { name: string::String },
}

#[k::constructors(sort = ModuleCheckerDiagnostic, result = k::KResult, internal)]
pub enum Diagnostic {
    #[k::syntax("#observedModuleDiagnostic({module}, {issue})")]
    Import {
        module: string::String,
        issue: ModuleCheckerIssue,
    },
    #[cfg(module_recovery)]
    #[k::syntax("#observedModuleBodyDiagnostic({module}, {reason})")]
    Body {
        module: string::String,
        reason: string::String,
    },
    #[cfg(module_recovery)]
    #[k::syntax("#observedModuleUnknownNamespace({module}, {name})")]
    UnknownNamespace {
        module: string::String,
        name: string::String,
    },
}

#[k::configuration]
pub struct ModuleDiagnosticInput {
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
    pub diagnostics: List<ModuleCheckerDiagnostic>,
}

impl ModuleDiagnosticInput {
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
            diagnostics: [],
        }
    }
}

#[k::end(finished)]
pub fn input_bound(
    k::cells! { diagnostics: k::configuration::Cell([]), .. }: ModuleDiagnosticInput,
) {
}
