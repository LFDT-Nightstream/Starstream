//! Checked modules retain module identities and direct dependency edges.

use crate::TypedProgram;
use k::builtin::{List, Map, string};

k::sorts! {
    TypedModuleGraph;
    TypedModule;
}

#[k::constructors(sort = TypedModuleGraph, result = k::KResult, internal)]
pub enum Graph {
    #[k::syntax("#typedModuleGraph({modules}, {entries})")]
    Modules {
        modules: List<TypedModule>,
        entries: List<string::String>,
    },
}

#[k::constructors(sort = TypedModule, result = k::KResult, internal)]
pub enum Module {
    #[k::syntax("#typedModule({id}, {program}, {imports})")]
    Module {
        id: string::String,
        program: TypedProgram,
        imports: Map<string::String, string::String>,
    },
}
