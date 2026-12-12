//! Select an entry from the checked artifact and lower it to a guest image.

use crate::capability::{DefinitionsNeedFunctionValues, ModulesNeedFunctionValues};
use crate::image::Program as Image;
use crate::lower_graph::{LowerGraph, LowerStandalone};
use k::builtin::{Bool, List, Set, list, string};
use starstream_typed_ast::module_graph::{Graph, TypedModule, TypedModuleGraph};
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
    needs_function_values: k::Term<Bool>,
) -> k::Term<PreparedImage>;

k::equations! {
    for Prepare;
    #[k::requires(string::eq(entry, "") && !DefinitionsNeedFunctionValues(definitions))]
    single_program: (Program::Definitions(definitions), entry) =>
        LowerStandalone(definitions);
    #[k::requires(string::eq(entry, "") && DefinitionsNeedFunctionValues(definitions))]
    standalone_function_values: (Program::Definitions(definitions), entry) =>
        Preparation::Refused("unsupported-function-value");
    #[k::requires(string::ne(entry, ""))]
    named_entry_needs_graph: (Program::Definitions(_), entry) =>
        Preparation::Refused("entry-requires-module-graph");
    select_graph_entry: (Graph::Modules(modules, entries), entry) => SelectEntry(modules, entries, entry);
}

k::equations! {
    for SelectEntry;
    #[k::requires(string::eq(entry, "") && list::size(entries) == 1)]
    only_entry: (modules, entries, entry) =>
        PrepareGraph(modules, entries, list::get(entries, 0), ModulesNeedFunctionValues(modules));
    #[k::requires(string::eq(entry, "") && list::size(entries) == 0)]
    no_entry: (_, entries, entry) => Preparation::Refused("missing-module-entry");
    #[k::requires(string::eq(entry, "") && list::size(entries) > 1)]
    multiple_entries: (_, entries, entry) => Preparation::Refused("ambiguous-module-entry");
    #[k::requires(string::ne(entry, "") && list::contains(entry, entries))]
    selected_entry: (modules, entries, entry) =>
        PrepareGraph(modules, entries, entry, ModulesNeedFunctionValues(modules));
    #[k::requires(string::ne(entry, "") && !list::contains(entry, entries))]
    entry_not_exported: (_, entries, entry) => Preparation::Refused("unknown-module-entry");
}

k::equations! {
    for PrepareGraph;
    link_guest: (modules, entries, entry, false) => LowerGraph(modules, entries, entry);
    graph_function_values: (_, _, _, true) => Preparation::Refused("unsupported-function-value");
}
