//! Select an entry from the checked artifact and lower it to a guest image.

use crate::capability::{DefinitionsContain, ModulesContain, Probe};
use crate::image::Program as Image;
use crate::lower_graph::{LowerGraph, LowerStandalone};
use k::builtin::{List, Set, list, set, string};
use starstream_typed_ast::module_graph::{
    Graph, Module, ReachableFrom, TypedModule, TypedModuleGraph,
};
use starstream_typed_ast::{Program, TypedProgram};

k::sorts! {
    ExecutionArtifact;
    impl ExecutionArtifact for TypedProgram, TypedModuleGraph;
    PreparedImage;
}

#[k::constructors(sort = PreparedImage, result = k::KResult, internal)]
pub enum Preparation {
    #[k::syntax("#readyGuest({image}, {owned_modules})")]
    Ready {
        image: Image,
        owned_modules: Set<string::String>,
    },
    #[k::syntax("#refusedGuest({reason})")]
    Refused { reason: string::String },
}

#[k::function(partial, internal)]
pub fn Prepare(
    artifact: k::Term<ExecutionArtifact>,
    entry: k::Term<string::String>,
) -> k::Term<PreparedImage>;

#[k::function(partial, internal)]
pub fn SelectEntry(
    modules: k::Term<List<TypedModule>>,
    entries: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<PreparedImage>;

#[k::function(partial)]
fn PrepareGraph(
    modules: k::Term<List<TypedModule>>,
    entries: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<PreparedImage> {
    // Follow imports across contract boundaries for execution. LowerGraph
    // separately limits direct exports to the selected contract and helpers.
    LinkAvailableModules(
        GuestModules(modules, ReachableFrom(modules, list::empty(), entry)),
        entries,
        entry,
    )
}

#[k::function(partial)]
fn LinkAvailableModules(
    available: k::Term<List<TypedModule>>,
    entries: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<PreparedImage> {
    if ModulesContain(available, Probe::FunctionValue()) {
        Preparation::Refused("unsupported-function-value")
    } else if ModulesContain(available, Probe::ClauseYield()) {
        Preparation::Refused("unsupported-yield-in-handler-clause")
    } else {
        LowerGraph(available, entries, entry)
    }
}

// A decoded graph may also supply independent token or hydrated UTXO
// providers with no path import. Keep supported providers in the index.
#[k::function(total)]
fn GuestModules(
    modules: k::Term<List<TypedModule>>,
    required: k::Term<Set<string::String>>,
) -> k::Term<List<TypedModule>>;

k::equations! {
    for GuestModules;
    no_modules: ([], _) => [];
    #[k::requires(!set::contains(id, required) && (DefinitionsContain(definitions, Probe::FunctionValue()) || DefinitionsContain(definitions, Probe::ClauseYield())))]
    skip_unsupported_source: ([Module::Module(id, Program::Definitions(definitions), _), rest @ ..], required) =>
        GuestModules(rest, required);
    #[k::requires(!set::contains(id, required) && (DefinitionsContain(definitions, Probe::FunctionValue()) || DefinitionsContain(definitions, Probe::ClauseYield())))]
    skip_unsupported_linked: ([Module::Linked(id, Program::Definitions(definitions), _, _), rest @ ..], required) =>
        GuestModules(rest, required);
    #[k::equation(owise)]
    retain_module: ([module, rest @ ..], required) =>
        list::concat(list::item(module), GuestModules(rest, required));
}

k::equations! {
    for Prepare;
    #[k::requires(string::eq(entry, "") && !DefinitionsContain(definitions, Probe::FunctionValue()) && !DefinitionsContain(definitions, Probe::ClauseYield()))]
    single_program: (Program::Definitions(definitions), entry) =>
        LowerStandalone(definitions);
    #[k::requires(string::eq(entry, "") && DefinitionsContain(definitions, Probe::FunctionValue()))]
    standalone_function_values: (Program::Definitions(definitions), entry) =>
        Preparation::Refused("unsupported-function-value");
    #[k::requires(string::eq(entry, "") && !DefinitionsContain(definitions, Probe::FunctionValue()) && DefinitionsContain(definitions, Probe::ClauseYield()))]
    standalone_clause_yield: (Program::Definitions(definitions), entry) =>
        Preparation::Refused("unsupported-yield-in-handler-clause");
    #[k::requires(string::ne(entry, ""))]
    named_entry_needs_graph: (Program::Definitions(_), entry) =>
        Preparation::Refused("entry-requires-module-graph");
    select_graph_entry: (Graph::Modules(modules, entries), entry) => SelectEntry(modules, entries, entry);
}

k::equations! {
    for SelectEntry;
    #[k::requires(string::eq(entry, "") && list::size(entries) == 1)]
    only_entry: (modules, entries, entry) =>
        PrepareGraph(modules, entries, list::get(entries, 0));
    #[k::requires(string::eq(entry, "") && list::size(entries) == 0)]
    no_entry: (_, entries, entry) => Preparation::Refused("missing-module-entry");
    #[k::requires(string::eq(entry, "") && list::size(entries) > 1)]
    multiple_entries: (_, entries, entry) => Preparation::Refused("ambiguous-module-entry");
    #[k::requires(string::ne(entry, "") && list::contains(entry, entries))]
    selected_entry: (modules, entries, entry) =>
        PrepareGraph(modules, entries, entry);
    #[k::requires(string::ne(entry, "") && !list::contains(entry, entries))]
    entry_not_exported: (_, entries, entry) => Preparation::Refused("unknown-module-entry");
}
