//! Resolved source and binary modules passed to static analysis.

use crate::SourceProgram;
use k::builtin::{Bytes, List, Map, string};

k::sorts! {
    SourceModuleGraph;
    ModuleNode;
}

#[k::constructors(sort = SourceModuleGraph, result = k::KResult, internal)]
pub enum Graph {
    #[k::syntax("#sourceModuleGraph({modules}, {entries})")]
    Modules {
        modules: List<ModuleNode>,
        entries: List<string::String>,
    },
}

#[k::constructors(sort = ModuleNode, result = k::KResult, internal)]
pub enum Module {
    #[k::syntax("#parsedModule({id}, {source}, {imports})")]
    Module {
        id: string::String,
        source: SourceProgram,
        imports: Map<string::String, string::String>,
    },
    #[k::syntax("#wasmModule({id}, {bytes})")]
    Wasm { id: string::String, bytes: Bytes },
}
