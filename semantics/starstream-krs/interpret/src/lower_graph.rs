//! Link the script exports reachable from a checked contract entry.

use crate::image::{Entries, Entrypoints, HasEntry, Image, Program as GuestImage};
use crate::lower::{LowerProgram, LowerScripts};
use crate::prepare::{Preparation, PreparedImage};
use k::builtin::{Bool, Int, List, Set, list, map, set, string};
use starstream_typed_ast::module_graph::{Module, TypedModule};
use starstream_typed_ast::Program;

#[k::function(partial, internal)]
pub fn LowerGraph(
    modules: k::Term<List<TypedModule>>, contracts: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<PreparedImage> {
    LinkModules(modules, 0, entry,
        ReachableModules(modules, list::size(modules) - 1, set::item(entry), set::from_list(contracts)),
        Preparation::Ready(Image::Functions(Entries::End(), Entries::End(), Image::End())), false)
}

// The graph is dependency-first. A reverse pass sees each reachable importer
// before any of its dependencies, even when several importers share a target.
#[k::function(partial, internal)]
pub fn ReachableModules(
    modules: k::Term<List<TypedModule>>, index: k::Term<Int>,
    reachable: k::Term<Set<string::String>>, contracts: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

#[k::function(partial, internal)]
pub fn IncludeDependencies(
    module: k::Term<TypedModule>, reachable: k::Term<Set<string::String>>,
    contracts: k::Term<Set<string::String>>,
) -> k::Term<Set<string::String>>;

k::equations! {
    for ReachableModules;
    #[k::requires(index >= 0)]
    visit_module: (modules, index, reachable, contracts) =>
        ReachableModules(modules, index - 1,
            IncludeDependencies(list::get(modules, index), reachable, contracts), contracts);
    #[k::requires(index < 0)]
    finished_reachability: (_, index, reachable, _) => reachable;
}

k::equations! {
    for IncludeDependencies;
    #[k::requires(set::contains(id, reachable))]
    include_dependencies: (Module::Module(id, _, imports), reachable, contracts) =>
        set::union(reachable, set::difference(set::from_list(map::values(imports)), contracts));
    #[k::requires(!set::contains(id, reachable))]
    skip_unreachable: (Module::Module(id, _, _), reachable, _) => reachable;
}

#[k::function(partial, internal)]
pub fn LinkModules(
    modules: k::Term<List<TypedModule>>, index: k::Term<Int>, entry: k::Term<string::String>,
    reachable: k::Term<Set<string::String>>, image: k::Term<PreparedImage>, found_entry: k::Term<Bool>,
) -> k::Term<PreparedImage>;

#[k::function(partial, internal)]
pub fn LinkModule(
    module: k::Term<TypedModule>, modules: k::Term<List<TypedModule>>, index: k::Term<Int>,
    entry: k::Term<string::String>, reachable: k::Term<Set<string::String>>,
    image: k::Term<PreparedImage>, found_entry: k::Term<Bool>,
) -> k::Term<PreparedImage>;

k::equations! {
    for LinkModules;
    link_error: (_, _, _, _, Preparation::Refused(reason), _) => Preparation::Refused(reason);
    #[k::requires(index < list::size(modules))]
    link_next: (modules, index, entry, reachable, Preparation::Ready(image), found_entry) =>
        LinkModule(list::get(modules, index), modules, index, entry, reachable, Preparation::Ready(image), found_entry);
    #[k::requires(index == list::size(modules))]
    linked: (modules, index, _, _, Preparation::Ready(image), true) => Preparation::Ready(image);
    #[k::requires(index == list::size(modules))]
    missing_entry: (modules, index, _, _, Preparation::Ready(_), false) => Preparation::Refused("missing-module-entry");
}

k::equations! {
    for LinkModule;
    #[k::requires(string::eq(id, entry))]
    link_entry: (Module::Module(id, Program::Definitions(definitions), _), modules, index, entry, reachable, image, _) =>
        LinkModules(modules, index + 1, entry, reachable, AddEntryImage(image, LowerProgram(definitions)), true);
    #[k::requires(string::ne(id, entry) && set::contains(id, reachable))]
    link_helper: (Module::Module(id, Program::Definitions(definitions), _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, AddGraphScripts(image, LowerScripts(definitions, 0, Entries::End())), found_entry);
    #[k::requires(string::ne(id, entry) && !set::contains(id, reachable))]
    skip_module: (Module::Module(id, _, _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, image, found_entry);
}

#[k::function(partial, internal)]
pub fn AddEntryImage(image: k::Term<PreparedImage>, entry: k::Term<GuestImage>) -> k::Term<PreparedImage>;

#[k::function(partial, internal)]
pub fn AddGraphScripts(image: k::Term<PreparedImage>, scripts: k::Term<Entrypoints>) -> k::Term<PreparedImage>;

k::equations! {
    for AddEntryImage;
    merge_entry: (Preparation::Ready(Image::Functions(scripts, _, _)), Image::Functions(entry, helpers, resources)) =>
        AddGraphScripts(Preparation::Ready(Image::Functions(scripts, helpers, resources)), entry);
}

k::equations! {
    for AddGraphScripts;
    prior_error: (Preparation::Refused(reason), _) => Preparation::Refused(reason);
    no_more_scripts: (Preparation::Ready(image), Entries::End()) => Preparation::Ready(image);
    #[k::requires(!HasEntry(scripts, name))]
    add_script: (Preparation::Ready(Image::Functions(scripts, helpers, resources)), Entries::Entry(name, body, rest)) =>
        AddGraphScripts(Preparation::Ready(Image::Functions(Entries::Entry(name, body, scripts), helpers, resources)), rest);
    #[k::requires(HasEntry(scripts, name))]
    duplicate_export: (Preparation::Ready(Image::Functions(scripts, _, _)), Entries::Entry(name, _, _)) =>
        Preparation::Refused("duplicate-script-export");
}
