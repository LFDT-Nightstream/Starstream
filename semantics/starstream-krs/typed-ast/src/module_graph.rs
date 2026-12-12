//! Checked modules retain module identities and direct dependency edges.

use crate::call::{CallTarget, SourceOrigin};
use crate::value_type::ValueType;
use crate::{Definition, Program, TypedDefinition, TypedProgram};
use k::builtin::{Bool, List, Map, Set, set, string};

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
    Wasm {
        id: string::String,
        exports: List<WasmExport>,
    },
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
    #[k::syntax(
        "#checkedImport({origin}, {local}, {target}, {parameters}, {result}, {capabilities})"
    )]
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
#[k::function(total, internal)]
pub fn ReachableFrom(
    modules: k::Term<List<TypedModule>>,
    entries: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<Set<string::String>> {
    VisitDependencies(modules, set::item(entry), set::from_list(entries))
}

// Checked graphs are dependency-first, so folding from the tail visits each
// reachable importer ahead of the dependencies that it adds to the set.
#[k::function(total)]
fn VisitDependencies(
    modules: k::Term<List<TypedModule>>,
    reachable: k::Term<Set<string::String>>,
    entries: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

#[k::function(total)]
fn IncludeModule(
    module: k::Term<TypedModule>,
    reachable: k::Term<Set<string::String>>,
    entries: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

#[k::function(total)]
fn IncludePathDependencies(
    definitions: k::Term<List<TypedDefinition>>,
    reachable: k::Term<Set<string::String>>,
    entries: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

k::equations! {
    for VisitDependencies;
    finished_membership: ([], reachable, _) => reachable;
    visit_importer: ([module, rest @ ..], reachable, entries) =>
        IncludeModule(module, VisitDependencies(rest, reachable, entries), entries);
}

k::equations! {
    for IncludeModule;
    include_legacy: (Module::Module(id, Program::Definitions(definitions), _), reachable, entries) =>
        IncludeReachable(set::contains(id, reachable), definitions, reachable, entries);
    include_resolved: (Module::Linked(id, Program::Definitions(definitions), _, _), reachable, entries) =>
        IncludeReachable(set::contains(id, reachable), definitions, reachable, entries);
    leave_wasm_out: (Module::Wasm(_, _), reachable, _) => reachable;
}

#[k::function(total)]
fn IncludeReachable(
    included: k::Term<Bool>,
    definitions: k::Term<List<TypedDefinition>>,
    reachable: k::Term<Set<string::String>>,
    entries: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

k::equations! {
    for IncludeReachable;
    included_module: (true, definitions, reachable, entries) =>
        IncludePathDependencies(definitions, reachable, entries);
    skipped_module: (false, _, reachable, _) => reachable;
}

k::equations! {
    for IncludePathDependencies;
    no_more_dependencies: ([], reachable, _) => reachable;
    include_path_dependency: ([Definition::PathDependency(_, target), rest @ ..], reachable, entries) =>
        IncludePathDependencies(rest, set::union(reachable, set::difference(set::item(target), entries)), entries);
    #[k::equation(owise)]
    skip_non_dependency: ([_, rest @ ..], reachable, entries) =>
        IncludePathDependencies(rest, reachable, entries);
}
