//! Check dependency-ordered source modules with the same declaration rules as single files.

use crate::abi::CollectAbis;
use crate::calls::CallableBindings;
use crate::plan::Binding;
use crate::declaration::{CheckDeclaration, DeclarationCheck, DefinitionResult};
use k::builtin::{KSequence, List, Map, Set, list, map, set, string};
use starstream_syntax::abi::AbiSignatures;
use starstream_syntax::imports::ModuleDeclaration;
use starstream_syntax::module_graph::{Graph as SourceGraph, Module as SourceModule, ParsedModule, SourceModuleGraph};
use starstream_syntax::{SourceDeclaration, SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::module_graph::{Graph as CheckedGraph, Module as CheckedModule, TypedModule, TypedModuleGraph};
use starstream_typed_ast::{Definition, Program, TypedDefinition};

k::sorts! { GraphStep: k::KItem; }

#[k::constructors(sort = GraphStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#openSourceGraph({graph})")]
    Open { graph: SourceModuleGraph },
    #[k::syntax("#nextSourceModule")]
    Next(),
    #[k::syntax("#visitModuleDeclaration({source})")]
    Visit { source: SourceProgram },
    #[k::syntax("#appendModuleDeclaration({result})")]
    Append { result: DefinitionResult },
    #[k::syntax("#sealTypedModule")]
    Seal(),
}

#[k::configuration]
pub struct CheckGraph {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub pending: List<ParsedModule>,
    #[k::cell]
    pub entries: List<string::String>,
    #[k::cell]
    pub seen: Set<string::String>,
    #[k::cell(name = "moduleId")]
    pub module_id: string::String,
    #[k::cell]
    pub imports: Map<string::String, string::String>,
    #[k::cell]
    pub abis: Map<SourceIdentifier, AbiSignatures>,
    #[k::cell(name = "callableBindings")]
    pub callable_bindings: Map<SourceIdentifier, Binding>,
    #[k::cell(name = "witBindings")]
    pub wit_bindings: Map<string::String, HostSignature>,
    #[k::cell]
    pub definitions: List<TypedDefinition>,
    #[k::cell]
    pub modules: List<TypedModule>,
    #[k::cell(name = "typedModuleGraph")]
    pub typed_module_graph: TypedModuleGraph,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub reason: string::String,
}

impl CheckGraph {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] graph: SourceModuleGraph,
        #[k::config_var(name = "WIT_BINDINGS", default = map::empty())] catalog: Map<string::String, HostSignature>,
    ) -> Self {
        Self {
            k: k::k![Control::Open(graph)],
            pending: [],
            entries: [],
            seen: set::empty(),
            module_id: "",
            imports: map::empty(),
            abis: map::empty(),
            callable_bindings: map::empty(),
            wit_bindings: catalog,
            definitions: [],
            modules: [],
            typed_module_graph: CheckedGraph::Modules([], []),
            outcome: "running",
            reason: "",
        }
    }
}

k::rules! {
    for CheckGraph;

    open_graph: {
        k: [Control::Open(SourceGraph::Modules(modules, roots))], pending: _, entries: _,
    } => { k: [Control::Next()], pending: modules, entries: roots };

    #[k::requires(!set::contains(id, seen))]
    begin_module: {
        k: [Control::Next()], pending: [SourceModule::Module(id, ast, edges), rest @ ..],
        seen, module_id: _, imports: _, abis: _, callable_bindings: _, wit_bindings, definitions: _,
    } => {
        k: [Control::Visit(ast), Control::Seal()],
        pending: rest, module_id: id, imports: edges, abis: CollectAbis(ast, map::empty()),
        callable_bindings: CallableBindings(ast, wit_bindings), definitions: [],
    };

    #[k::requires(set::contains(id, seen))]
    duplicate_module: {
        k: [Control::Next()], pending: [SourceModule::Module(id, _, _), ..], seen, outcome: _, reason: _,
    } => { k: [], outcome: "rejected", reason: "duplicate-module" };

    visit_declarations: {
        k: [Control::Visit(SourceDeclarations::More(head, rest)), ..],
    } => { k: [Control::Visit(head), Control::Visit(rest), ..] };

    visit_declaration: {
        k: [Control::Visit(declaration), ..], abis, callable_bindings, wit_bindings, imports, seen,
    } => { k: [Control::Append(CheckModuleDeclaration(declaration, abis, callable_bindings, wit_bindings, imports, seen)), ..] }
        where declaration: SourceDeclaration;

    append_definition: {
        k: [Control::Append(DeclarationCheck::Ready(definition)), ..], definitions,
    } => { k: [..], definitions: list::concat(definitions, list::item(definition)) };

    reject_definition: {
        k: [Control::Append(DeclarationCheck::Rejected(error)), ..], outcome: _, reason: _,
    } => { k: [], outcome: "rejected", reason: error };

    unsupported_definition: {
        k: [Control::Append(DeclarationCheck::Unsupported(error)), ..], outcome: _, reason: _,
    } => { k: [], outcome: "unsupported", reason: error };

    seal_module: {
        k: [Control::Seal()], module_id: id, definitions, imports, seen, modules,
    } => {
        k: [Control::Next()],
        seen: set::union(seen, set::item(id)),
        modules: list::concat(modules, list::item(CheckedModule::Module(id, Program::Definitions(definitions), imports))),
    };

    #[k::requires(set::is_subset(set::from_list(entries), seen))]
    publish_graph: {
        k: [Control::Next()], pending: [], entries, seen, modules, outcome: _, typed_module_graph: _,
    } => { k: [], outcome: "completed", typed_module_graph: CheckedGraph::Modules(modules, entries) };

    #[k::requires(!set::is_subset(set::from_list(entries), seen))]
    missing_entry: {
        k: [Control::Next()], pending: [], entries, seen, outcome: _, reason: _,
    } => { k: [], outcome: "rejected", reason: "missing-module-entry" };
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed"))]
pub fn complete(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: CheckGraph,
) {}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "rejected"))]
pub fn reject(
    outcome: k::Term<string::String>, reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: CheckGraph,
) -> k::Term<string::String> {
    reason
}

#[k::function(partial, internal)]
pub fn CheckModuleDeclaration(
    declaration: k::Term<SourceDeclaration>, abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
    runtime: k::Term<Map<SourceIdentifier, Binding>>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    imports: k::Term<Map<string::String, string::String>>, seen: k::Term<Set<string::String>>,
) -> k::Term<DefinitionResult>;

#[k::function(total, internal)]
pub fn CheckDependency(
    path: k::Term<string::String>, target: k::Term<string::String>, seen: k::Term<Set<string::String>>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckModuleDeclaration;
    #[k::requires(map::in_keys(path, imports))]
    resolved_dependency: (ModuleDeclaration::ImportDependency(path), _, _, _, imports, seen) =>
        CheckDependency(path, map::get(imports, path), seen);
    #[k::requires(!map::in_keys(path, imports))]
    unresolved_dependency: (ModuleDeclaration::ImportDependency(path), _, _, _, imports, _) =>
        DeclarationCheck::Rejected("unresolved-module-import");
    #[k::equation(owise)]
    check_declaration: (declaration, abis, runtime, catalog, _, _) => CheckDeclaration(declaration, abis, runtime, catalog);
}

k::equations! {
    for CheckDependency;
    #[k::requires(set::contains(target, seen))]
    resolved_path: (path, target, seen) => DeclarationCheck::Ready(Definition::PathDependency(path, target));
    #[k::requires(!set::contains(target, seen))]
    dependency_not_available: (_, target, seen) => DeclarationCheck::Rejected("module-dependency-order");
}
