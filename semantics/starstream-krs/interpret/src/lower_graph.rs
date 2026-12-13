//! Link the script exports reachable from a checked contract entry.

use crate::image::{Entries, Entrypoints, HasEntry, Image, Program as GuestImage};
use crate::link::{IndexDefinitions, IndexModules};
use crate::lower::{LowerProgram, LowerScripts};
use crate::prepare::{Preparation, PreparedImage};
use k::builtin::{Bool, Int, List, Set, list, map, set, string};
use starstream_typed_ast::call::{DeclId, DeclKind};
use starstream_typed_ast::module_graph::{Module, ReachableFrom, TypedModule};
use starstream_typed_ast::{Program, TypedDefinition};

#[k::function(partial, internal)]
pub fn LowerStandalone(definitions: k::Term<List<TypedDefinition>>) -> k::Term<PreparedImage> {
    AddEntryImage(
        Preparation::Ready(
            Image::Linked(
                IndexDefinitions("", definitions, 0, 0, map::empty()),
                map::empty(),
                Image::Functions(Entries::End(), Entries::End(), Image::End()),
            ),
            set::item(""),
        ),
        "",
        LowerProgram(definitions),
    )
}

#[k::function(partial, internal)]
pub fn LowerGraph(
    modules: k::Term<List<TypedModule>>,
    contracts: k::Term<List<string::String>>,
    entry: k::Term<string::String>,
) -> k::Term<PreparedImage> {
    LinkSelectedGraph(modules, entry, ReachableFrom(modules, contracts, entry))
}

#[k::function(partial)]
fn LinkSelectedGraph(
    modules: k::Term<List<TypedModule>>,
    entry: k::Term<string::String>,
    reachable: k::Term<Set<string::String>>,
) -> k::Term<PreparedImage> {
    LinkModules(
        modules,
        0,
        entry,
        reachable,
        Preparation::Ready(
            Image::Linked(
                IndexModules(modules, 0, map::empty()),
                map::empty(),
                Image::Functions(Entries::End(), Entries::End(), Image::End()),
            ),
            reachable,
        ),
        false,
    )
}

#[k::function(partial, internal)]
pub fn LinkModules(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    entry: k::Term<string::String>,
    reachable: k::Term<Set<string::String>>,
    image: k::Term<PreparedImage>,
    found_entry: k::Term<Bool>,
) -> k::Term<PreparedImage>;

#[k::function(partial, internal)]
pub fn LinkModule(
    module: k::Term<TypedModule>,
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    entry: k::Term<string::String>,
    reachable: k::Term<Set<string::String>>,
    image: k::Term<PreparedImage>,
    found_entry: k::Term<Bool>,
) -> k::Term<PreparedImage>;

k::equations! {
    for LinkModules;
    link_error: (_, _, _, _, Preparation::Refused(reason), _) => Preparation::Refused(reason);
    #[k::requires(index < list::size(modules))]
    link_next: (modules, index, entry, reachable, state @ Preparation::Ready(_, _), found_entry) =>
        LinkModule(list::get(modules, index), modules, index, entry, reachable, state, found_entry);
    #[k::requires(index == list::size(modules))]
    linked: (modules, index, _, _, state @ Preparation::Ready(_, _), true) => state;
    #[k::requires(index == list::size(modules))]
    missing_entry: (modules, index, _, _, Preparation::Ready(_, _), false) => Preparation::Refused("missing-module-entry");
}

k::equations! {
    for LinkModule;
    #[k::requires(string::eq(id, entry))]
    link_resolved_entry: (Module::Linked(id, Program::Definitions(definitions), _, _), modules, index, entry, reachable, image, _) =>
        LinkModules(modules, index + 1, entry, reachable, AddEntryImage(image, id, LowerProgram(definitions)), true);
    #[k::requires(string::ne(id, entry) && set::contains(id, reachable))]
    link_resolved_helper: (Module::Linked(id, Program::Definitions(definitions), _, _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, AddGraphScripts(image, id, LowerScripts(definitions, 0, Entries::End())), found_entry);
    #[k::requires(string::ne(id, entry) && !set::contains(id, reachable))]
    skip_resolved_module: (Module::Linked(id, _, _, _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, image, found_entry);
    #[k::requires(string::eq(id, entry))]
    link_entry: (Module::Module(id, Program::Definitions(definitions), _), modules, index, entry, reachable, image, _) =>
        LinkModules(modules, index + 1, entry, reachable, AddEntryImage(image, id, LowerProgram(definitions)), true);
    #[k::requires(string::ne(id, entry) && set::contains(id, reachable))]
    link_helper: (Module::Module(id, Program::Definitions(definitions), _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, AddGraphScripts(image, id, LowerScripts(definitions, 0, Entries::End())), found_entry);
    #[k::requires(string::ne(id, entry) && !set::contains(id, reachable))]
    skip_module: (Module::Module(id, _, _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, image, found_entry);
    leave_wasm_execution_to_host: (Module::Wasm(_, _), modules, index, entry, reachable, image, found_entry) =>
        LinkModules(modules, index + 1, entry, reachable, image, found_entry);
}

#[k::function(partial, internal)]
pub fn AddEntryImage(
    image: k::Term<PreparedImage>,
    module: k::Term<string::String>,
    entry: k::Term<GuestImage>,
) -> k::Term<PreparedImage>;

#[k::function(partial, internal)]
pub fn AddGraphScripts(
    image: k::Term<PreparedImage>,
    module: k::Term<string::String>,
    scripts: k::Term<Entrypoints>,
) -> k::Term<PreparedImage>;

k::equations! {
    for AddEntryImage;
    merge_entry: (Preparation::Ready(Image::Linked(decls, exports, Image::Functions(scripts, _, _)), owned),
            module, Image::Functions(entry, helpers, resources)) =>
        AddGraphScripts(Preparation::Ready(Image::Linked(decls, exports, Image::Functions(scripts, helpers, resources)), owned),
            module, entry);
}

k::equations! {
    for AddGraphScripts;
    no_more_scripts: (image @ Preparation::Ready(_, _), _, Entries::End()) => image;
    #[k::requires(!HasEntry(scripts, name))]
    add_script: (Preparation::Ready(Image::Linked(decls, exports, Image::Functions(scripts, helpers, resources)), owned),
            module, Entries::Entry(name, body, rest)) =>
        AddGraphScripts(Preparation::Ready(Image::Linked(decls,
            map::update(exports, name, DeclId::Declared(module, DeclKind::Coordinator(), name)),
            Image::Functions(Entries::Entry(name, body, scripts), helpers, resources)), owned), module, rest);
    #[k::requires(HasEntry(scripts, name))]
    duplicate_export: (Preparation::Ready(Image::Linked(_, _, Image::Functions(scripts, _, _)), _),
            _, Entries::Entry(name, _, _)) =>
        Preparation::Refused("duplicate-script-export");
}
