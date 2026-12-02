//! Parsed modules and resolved filesystem identities passed to static analysis.

use crate::SourceProgram;
use k::builtin::{List, Map, string};

k::sorts! {
    SourceModuleGraph;
    ParsedModule;
}

#[k::constructors(sort = SourceModuleGraph, result = k::KResult, internal)]
pub enum Graph {
    #[k::syntax("#sourceModuleGraph({modules}, {entries})")]
    Modules {
        modules: List<ParsedModule>,
        entries: List<string::String>,
    },
}

#[k::constructors(sort = ParsedModule, result = k::KResult, internal)]
pub enum Module {
    #[k::syntax("#parsedModule({id}, {source}, {imports})")]
    Module {
        id: string::String,
        source: SourceProgram,
        imports: Map<string::String, string::String>,
    },
}
