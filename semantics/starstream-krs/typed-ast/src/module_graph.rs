//! Checked modules retain module identities and direct dependency edges.

use crate::TypedProgram;
use crate::call::{CallTarget, SourceOrigin};
use crate::value_type::ValueType;
use k::builtin::{Int, List, Map, Set, list, map, set, string};

k::sorts! {
    TypedModuleGraph;
    TypedModule;
    CheckedImport;
    WasmExport;
}

#[k::constructors(sort = TypedModuleGraph, result = k::KResult, internal)]
pub enum Graph {
    #[k::symbol("checkedGraphModules")]
    #[k::syntax("#typedModuleGraph({modules}, {entries})")]
    Modules {
        modules: List<TypedModule>,
        entries: List<string::String>,
    },
}

#[k::constructors(sort = TypedModule, result = k::KResult, internal)]
pub enum Module {
    #[k::symbol("checkedModuleModule")]
    #[k::syntax("#typedModule({id}, {program}, {imports})")]
    Module {
        id: string::String,
        program: TypedProgram,
        imports: Map<string::String, string::String>,
    },
    #[k::syntax("#linkedTypedModule({id}, {program}, {imports}, {bindings})")]
    Linked {
        id: string::String,
        program: TypedProgram,
        imports: Map<string::String, string::String>,
        bindings: List<CheckedImport>,
    },
    #[k::symbol("checkedModuleWasm")]
    #[k::syntax("#typedWasmModule({id}, {exports})")]
    Wasm { id: string::String, exports: List<WasmExport> },
}

#[k::constructors(sort = WasmExport, result = k::KResult, internal)]
pub enum WasmFunction {
    #[k::syntax("#wasmExport({name}, {source_name}, {parameters}, {result})")]
    Export {
        name: string::String,
        source_name: string::String,
        parameters: List<ValueType>,
        result: ValueType,
    },
}

#[k::constructors(sort = CheckedImport, result = k::KResult, internal)]
pub enum Import {
    #[k::syntax("#checkedImport({origin}, {local}, {target}, {parameters}, {result}, {capabilities})")]
    Binding {
        origin: SourceOrigin,
        local: string::String,
        target: CallTarget,
        parameters: List<ValueType>,
        result: ValueType,
        capabilities: List<string::String>,
    },
}

/// Module bodies included in one contract, following dependencies through
/// helper modules. Other declared contracts have their own components.
#[k::function(partial, internal)]
pub fn ReachableFrom(
    modules: k::Term<List<TypedModule>>,
    entries: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<Set<string::String>> {
    VisitDependencies(modules, list::size(modules) - 1, set::item(entry), set::from_list(entries))
}

// Checked graphs are dependency-first, so a reverse pass visits each
// reachable importer ahead of the dependencies that it adds to the set.
#[k::function(partial)]
fn VisitDependencies(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    reachable: k::Term<Set<string::String>>,
    entries: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

#[k::function(partial)]
fn IncludeModule(
    module: k::Term<TypedModule>,
    reachable: k::Term<Set<string::String>>,
    entries: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

k::equations! {
    for VisitDependencies;
    #[k::requires(index >= 0)]
    visit_importer: (modules, index, reachable, entries) =>
        VisitDependencies(modules, index - 1,
            IncludeModule(list::get(modules, index), reachable, entries), entries);
    #[k::requires(index < 0)]
    finished_membership: (_, index, reachable, _) => reachable;
}

k::equations! {
    for IncludeModule;
    #[k::requires(set::contains(id, reachable))]
    include_legacy: (Module::Module(id, _, imports), reachable, entries) =>
        set::union(reachable, set::difference(set::from_list(map::values(imports)), entries));
    #[k::requires(set::contains(id, reachable))]
    include_resolved: (Module::Linked(id, _, imports, _), reachable, entries) =>
        set::union(reachable, set::difference(set::from_list(map::values(imports)), entries));
    #[k::equation(owise)]
    leave_unreachable_out: (_, reachable, _) => reachable;
}
