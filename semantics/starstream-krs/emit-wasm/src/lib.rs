//! Lower a checked Starstream program or selected contract to core Wasm and WIT.

#[cfg(emit_mode = "typed_core")]
mod core;

#[cfg(emit_mode = "script_abi")]
mod script_abi;

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
mod component;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
mod coordinator;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
mod graph;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
mod imports;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
mod integer;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
mod lower;

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use component::EmitWorld;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use coordinator::MissingDigests;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use graph::{EmitGraphModule, EmitGraphWorld, GraphCoordinatorImports, GraphHostPackages};
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use imports::{CollectHostPackages, Imports};
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use k::builtin::{Bool, KSequence, List, Map, Set, list, map, set, string};
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use lower::EmitModule;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use starstream_typed_ast::call::DeclarationId;
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use starstream_typed_ast::module_graph::{Graph, ReachableFrom, TypedModule, TypedModuleGraph};
#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
use starstream_typed_ast::{Program, TypedProgram};

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
k::sorts! {
    WasmControl: k::KItem;
    WasmArtifact;
    impl WasmArtifact for TypedProgram, TypedModuleGraph;
}

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
#[k::constructors(sort = WasmControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#emitWasm({program}, {entry}, {checked})")]
    Emit {
        program: WasmArtifact,
        entry: string::String,
        checked: Bool,
    },
    #[k::syntax("#linkWasm({modules}, {reachable}, {coordinators}, {checked})")]
    Link {
        modules: List<TypedModule>,
        reachable: Set<string::String>,
        coordinators: List<DeclarationId>,
        checked: Bool,
    },
    #[k::syntax("#assembleWasm({modules}, {reachable}, {coordinators}, {missing}, {checked})")]
    Assemble {
        modules: List<TypedModule>,
        reachable: Set<string::String>,
        coordinators: List<DeclarationId>,
        missing: List<string::String>,
        checked: Bool,
    },
}

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
#[k::configuration]
pub struct Codegen {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub wat: string::String,
    #[k::cell]
    pub wit: string::String,
    #[k::cell]
    pub reason: string::String,
    #[k::cell]
    pub digests: Map<string::String, string::String>,
    #[k::cell]
    pub dependencies: List<string::String>,
}

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
impl Codegen {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] program: WasmArtifact,
        #[k::config_var(name = "ENTRY", default = "")] entry: string::String,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] check_overflows: Bool,
        #[k::config_var(name = "DIGESTS", default = map::empty())] digests: Map<
            string::String,
            string::String,
        >,
    ) -> Self {
        Self {
            k: k::k![Control::Emit(program, entry, check_overflows)],
            wat: "",
            wit: "",
            reason: "",
            digests,
            dependencies: [],
        }
    }
}

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
k::rules! {
    for Codegen;

    emit: {
        k: [Control::Emit(Program::Definitions(definitions), "", checked)], wat: _, wit: _,
    } => {
        k: [], wat: EmitModule(definitions, CollectHostPackages(definitions, 0, Imports::Packages([], map::empty())), checked),
        wit: EmitWorld(definitions, CollectHostPackages(definitions, 0, Imports::Packages([], map::empty()))),
    };

    #[k::requires(string::ne(entry, ""))]
    refuse_named_single_program: {
        k: [Control::Emit(Program::Definitions(_), entry, _)], reason: _,
    } => { k: [], reason: "entry-requires-module-graph" };

    #[k::requires(list::size(entries) == 1)]
    select_sole_contract: {
        k: [Control::Emit(Graph::Modules(modules, entries), "", checked)],
    } => {
        k: [Control::Emit(Graph::Modules(modules, entries), list::get(entries, 0), checked)],
    };

    #[k::requires(string::ne(entry, "") && set::contains(entry, set::from_list(entries)))]
    plan_graph: {
        k: [Control::Emit(Graph::Modules(modules, entries), entry, checked)],
    } => {
        k: [Control::Link(modules, ReachableFrom(modules, entries, entry),
            GraphCoordinatorImports(modules, 0, ReachableFrom(modules, entries, entry), []), checked)],
    };

    collect_required_artifacts: {
        k: [Control::Link(modules, reachable, coordinators, checked)], digests,
    } => {
        k: [Control::Assemble(modules, reachable, coordinators, MissingDigests(coordinators, 0, digests, []), checked)],
    };

    #[k::requires(list::size(missing) > 0)]
    missing_link_artifacts: {
        k: [Control::Assemble(_, _, _, missing, _)], reason: _, dependencies: _,
    } => {
        k: [], reason: "link-digests-required", dependencies: missing,
    };

    #[k::requires(list::size(missing) == 0)]
    emit_graph: {
        k: [Control::Assemble(modules, reachable, coordinators, missing, checked)], digests, wat: _, wit: _,
    } => {
        k: [],
        wat: EmitGraphModule(modules, reachable,
            GraphHostPackages(modules, 0, reachable, Imports::Packages([], map::empty())), coordinators, checked),
        wit: EmitGraphWorld(modules, reachable,
            GraphHostPackages(modules, 0, reachable, Imports::Packages([], map::empty())), coordinators, digests),
    };

    #[k::requires(list::size(entries) != 1)]
    missing_graph_selection: {
        k: [Control::Emit(Graph::Modules(_, entries), "", _)], reason: _,
    } => { k: [], reason: "select-contract-entry" };

    #[k::requires(string::ne(entry, "") && !set::contains(entry, set::from_list(entries)))]
    unknown_graph_selection: {
        k: [Control::Emit(Graph::Modules(_, entries), entry, _)], reason: _,
    } => { k: [], reason: "unknown-contract-entry" };
}

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
#[k::end(finished)]
#[k::requires(string::ne(wat, ""))]
pub fn emitted(
    wat: k::Term<string::String>,
    k::cells! { wat: k::configuration::Cell(wat), .. }: Codegen,
) {
}

#[cfg(not(any(emit_mode = "typed_core", emit_mode = "script_abi")))]
#[k::end(refused)]
#[k::requires(string::ne(reason, ""))]
pub fn refused(
    reason: k::Term<string::String>,
    k::cells! { reason: k::configuration::Cell(reason), .. }: Codegen,
) -> k::Term<string::String> {
    reason
}
