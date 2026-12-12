//! Select the modules that contribute to one component.

use crate::component::{EmitExports, RenderWorld};
use crate::coordinator::{
    CollectCoordinatorImports, FindExport, RenderCoordinatorCore, RenderCoordinatorWit,
};
use crate::imports::{CollectHostPackages, HostPackages};
use crate::lower::{EmitFunctions, Join, RenderModule};
use k::builtin::{Bool, Int, List, Map, Set, list, map, set, string};
use starstream_typed_ast::call::{DeclId, DeclarationId};
use starstream_typed_ast::module_graph::{CheckedImport, Module, TypedModule};
use starstream_typed_ast::{Program, TypedDefinition};

#[k::function(partial, internal)]
pub fn EmitGraphModule(
    modules: k::Term<List<TypedModule>>,
    reachable: k::Term<Set<string::String>>,
    imports: k::Term<HostPackages>,
    coordinators: k::Term<List<DeclarationId>>,
    checked: k::Term<Bool>,
) -> k::Term<string::String> {
    RenderModule(
        imports,
        CoordinatorCoreImports(coordinators, 0, modules),
        GraphFunctions(modules, 0, reachable, checked),
    )
}

#[k::function(partial, internal)]
pub fn EmitGraphWorld(
    modules: k::Term<List<TypedModule>>,
    reachable: k::Term<Set<string::String>>,
    imports: k::Term<HostPackages>,
    coordinators: k::Term<List<DeclarationId>>,
    digests: k::Term<Map<string::String, string::String>>,
) -> k::Term<string::String>;

k::equations! {
    for EmitGraphWorld;
    #[k::requires(list::size(coordinators) == 0)]
    local_world: (modules, reachable, imports, coordinators, _) =>
        RenderWorld(imports, "", "", GraphExports(modules, 0, reachable));
    #[k::requires(list::size(coordinators) > 0)]
    linked_world: (modules, reachable, imports, coordinators, digests) => RenderWorld(imports,
        Join("package starstream:contract {\n  interface scripts {\n",
            CoordinatorWitImports(coordinators, 0, modules, digests), "  }\n}\n", ""),
        "  import starstream:contract/scripts;\n", GraphExports(modules, 0, reachable));
}

#[k::function(partial)]
fn EmissionModuleId(module: k::Term<TypedModule>) -> k::Term<string::String>;

k::equations! {
    for EmissionModuleId;
    legacy_module_id: (Module::Module(id, _, _)) => id;
    linked_module_id: (Module::Linked(id, _, _, _)) => id;
}

#[k::function(partial, internal)]
pub fn GraphCoordinatorImports(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    reachable: k::Term<Set<string::String>>,
    coordinators: k::Term<List<DeclarationId>>,
) -> k::Term<List<DeclarationId>>;

k::equations! {
    for GraphCoordinatorImports;
    #[k::requires(index == list::size(modules))]
    graph_coordinators_done: (modules, index, _, coordinators) => coordinators;
    #[k::requires(index < list::size(modules) && set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    collect_graph_coordinators: (modules, index, reachable, coordinators) => GraphCoordinatorImports(modules, index + 1,
        reachable, CollectCoordinatorImports(ModuleBindings(list::get(modules, index)), 0, coordinators));
    #[k::requires(index < list::size(modules) && !set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    skip_graph_coordinators: (modules, index, reachable, coordinators) => GraphCoordinatorImports(modules, index + 1, reachable, coordinators);
}

#[k::function(partial)]
fn ModuleBindings(module: k::Term<TypedModule>) -> k::Term<List<CheckedImport>>;

k::equations! {
    for ModuleBindings;
    legacy_module_bindings: (Module::Module(_, _, _)) => [];
    resolved_module_bindings: (Module::Linked(_, _, _, bindings)) => bindings;
}

#[k::function(partial)]
fn CoordinatorCoreImports(
    imports: k::Term<List<DeclarationId>>,
    index: k::Term<Int>,
    modules: k::Term<List<TypedModule>>,
) -> k::Term<string::String>;

k::equations! {
    for CoordinatorCoreImports;
    #[k::requires(index == list::size(imports))]
    imported_all_coordinators: (imports, index, _) => "";
    #[k::requires(index < list::size(imports))]
    import_coordinator_core: (imports, index, modules) => string::concat(
        RenderCoordinatorCore(list::get(imports, index), CoordinatorDefinition(list::get(imports, index), modules)),
        CoordinatorCoreImports(imports, index + 1, modules));
}

#[k::function(partial)]
fn CoordinatorWitImports(
    imports: k::Term<List<DeclarationId>>,
    index: k::Term<Int>,
    modules: k::Term<List<TypedModule>>,
    digests: k::Term<Map<string::String, string::String>>,
) -> k::Term<string::String>;

k::equations! {
    for CoordinatorWitImports;
    #[k::requires(index == list::size(imports))]
    imported_all_coordinator_wit: (imports, index, _, _) => "";
    #[k::requires(index < list::size(imports))]
    import_coordinator_wit: (imports, index, modules, digests) => string::concat(
        RenderLinkedWit(list::get(imports, index), modules, digests), CoordinatorWitImports(imports, index + 1, modules, digests));
}

#[k::function(partial)]
fn RenderLinkedWit(
    target: k::Term<DeclarationId>,
    modules: k::Term<List<TypedModule>>,
    digests: k::Term<Map<string::String, string::String>>,
) -> k::Term<string::String>;

k::equations! {
    for RenderLinkedWit;
    linked_wit: (DeclId::Declared(module, kind, name), modules, digests) => RenderCoordinatorWit(
        CoordinatorDefinition(DeclId::Declared(module, kind, name), modules), map::get(digests, module));
}

#[k::function(partial)]
fn CoordinatorDefinition(
    target: k::Term<DeclarationId>,
    modules: k::Term<List<TypedModule>>,
) -> k::Term<TypedDefinition>;

k::equations! {
    for CoordinatorDefinition;
    find_coordinator_definition: (DeclId::Declared(module, _, name), modules) =>
        FindExport(ModuleDefinitions(FindModule(modules, 0, module)), 0, name);
}

#[k::function(partial)]
fn FindModule(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    id: k::Term<string::String>,
) -> k::Term<TypedModule>;

k::equations! {
    for FindModule;
    #[k::requires(index < list::size(modules) && string::eq(EmissionModuleId(list::get(modules, index)), id))]
    found_module: (modules, index, id) => list::get(modules, index);
    #[k::requires(index < list::size(modules) && string::ne(EmissionModuleId(list::get(modules, index)), id))]
    continue_module_lookup: (modules, index, id) => FindModule(modules, index + 1, id);
}

#[k::function(partial)]
fn ModuleDefinitions(module: k::Term<TypedModule>) -> k::Term<List<TypedDefinition>>;

k::equations! {
    for ModuleDefinitions;
    legacy_module: (Module::Module(_, Program::Definitions(definitions), _)) => definitions;
    linked_module: (Module::Linked(_, Program::Definitions(definitions), _, _)) => definitions;
}

#[k::function(partial)]
fn GraphFunctions(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    reachable: k::Term<Set<string::String>>,
    checked: k::Term<Bool>,
) -> k::Term<string::String>;

k::equations! {
    for GraphFunctions;
    #[k::requires(index == list::size(modules))]
    graph_functions_done: (modules, index, _, _) => "";
    #[k::requires(index < list::size(modules) && set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    emit_module_functions: (modules, index, reachable, checked) => string::concat(
        EmitFunctions(ModuleDefinitions(list::get(modules, index)), 0,
            EmissionModuleId(list::get(modules, index)), checked), GraphFunctions(modules, index + 1, reachable, checked));
    #[k::requires(index < list::size(modules) && !set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    skip_module_functions: (modules, index, reachable, checked) =>
        GraphFunctions(modules, index + 1, reachable, checked);
}

#[k::function(partial)]
fn GraphExports(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    reachable: k::Term<Set<string::String>>,
) -> k::Term<string::String>;

k::equations! {
    for GraphExports;
    #[k::requires(index == list::size(modules))]
    graph_exports_done: (modules, index, _) => "";
    #[k::requires(index < list::size(modules) && set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    emit_module_exports: (modules, index, reachable) => string::concat(
        EmitExports(ModuleDefinitions(list::get(modules, index)), 0, EmissionModuleId(list::get(modules, index))),
        GraphExports(modules, index + 1, reachable));
    #[k::requires(index < list::size(modules) && !set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    skip_module_exports: (modules, index, reachable) => GraphExports(modules, index + 1, reachable);
}

#[k::function(partial, internal)]
pub fn GraphHostPackages(
    modules: k::Term<List<TypedModule>>,
    index: k::Term<Int>,
    reachable: k::Term<Set<string::String>>,
    packages: k::Term<HostPackages>,
) -> k::Term<HostPackages>;

k::equations! {
    for GraphHostPackages;
    #[k::requires(index == list::size(modules))]
    graph_imports_done: (modules, index, _, packages) => packages;
    #[k::requires(index < list::size(modules) && set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    collect_module_imports: (modules, index, reachable, packages) => GraphHostPackages(modules, index + 1, reachable,
        CollectHostPackages(ModuleDefinitions(list::get(modules, index)), 0, packages));
    #[k::requires(index < list::size(modules) && !set::contains(EmissionModuleId(list::get(modules, index)), reachable))]
    skip_module_imports: (modules, index, reachable, packages) => GraphHostPackages(modules, index + 1, reachable, packages);
}
