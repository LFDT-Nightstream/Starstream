//! Core and component import declarations keyed by the resolved WIT identity.

use crate::component::WitType;
use crate::lower::{EncodeName, Join, WasmValueResult};
use k::builtin::{Bool, Int, List, Map, list, map, string};
use starstream_syntax::PrimitiveType;
use starstream_typed_ast::host::{Function, HostFunction, Import, Signature, TypedHostImport};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Definition, TypedDefinition};

k::sorts! { HostPackages; HostInterfaces; HostFunctions; HostImportFormat; }

#[k::constructors(sort = HostPackages, result = k::KResult, internal)]
pub enum Imports {
    #[k::syntax("#hostPackages({order}, {packages})")]
    Packages {
        order: List<string::String>,
        packages: Map<string::String, HostInterfaces>,
    },
}

#[k::constructors(sort = HostInterfaces, result = k::KResult, internal)]
pub enum Package {
    #[k::syntax("#hostInterfaces({order}, {interfaces})")]
    Interfaces {
        order: List<string::String>,
        interfaces: Map<string::String, HostFunctions>,
    },
}

#[k::constructors(sort = HostFunctions, result = k::KResult, internal)]
pub enum Interface {
    #[k::syntax("#hostFunctions({order}, {functions})")]
    Functions {
        order: List<string::String>,
        functions: Map<string::String, ValueType>,
    },
}

#[k::constructors(sort = HostImportFormat, result = k::KResult, internal)]
pub enum Format {
    #[k::syntax("#coreHostImports")]
    Core(),
    #[k::syntax("#witHostImports")]
    World(),
    #[k::syntax("#witHostPackages")]
    Packages(),
}

#[k::function(partial, internal)]
pub fn CollectHostPackages(
    definitions: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
    packages: k::Term<HostPackages>,
) -> k::Term<HostPackages>;

k::equations! {
    for CollectHostPackages;
    #[k::requires(index == list::size(definitions))]
    all_definitions: (definitions, index, packages) => packages;
    #[k::requires(index < list::size(definitions))]
    next_definition: (definitions, index, packages) => CollectHostPackages(definitions, index + 1,
        CollectHostDeclaration(list::get(definitions, index), packages));
}

#[k::function(partial)]
fn CollectHostDeclaration(
    definition: k::Term<TypedDefinition>,
    packages: k::Term<HostPackages>,
) -> k::Term<HostPackages>;

k::equations! {
    for CollectHostDeclaration;
    host_declaration: (Definition::HostImports(imports), packages) => CollectHostFunctions(imports, 0, packages);
    #[k::equation(owise)]
    other_declaration: (_, packages) => packages;
}

#[k::function(partial)]
fn CollectHostFunctions(
    imports: k::Term<List<TypedHostImport>>,
    index: k::Term<Int>,
    packages: k::Term<HostPackages>,
) -> k::Term<HostPackages>;

k::equations! {
    for CollectHostFunctions;
    #[k::requires(index == list::size(imports))]
    all_imports: (imports, index, packages) => packages;
    #[k::requires(index < list::size(imports))]
    next_import: (imports, index, packages) => CollectHostFunctions(imports, index + 1,
        AddHostFunction(list::get(imports, index), packages));
}

#[k::function(partial)]
fn AddHostFunction(
    import: k::Term<TypedHostImport>,
    packages: k::Term<HostPackages>,
) -> k::Term<HostPackages>;

k::equations! {
    for AddHostFunction;
    #[k::requires(list::size(parameters) == 0)]
    nullary_host_function: (Import::Import(_, Signature::Runtime(Function::Wit(namespace, package, interface, name),
            parameters, result)), packages) =>
        StoreHostFunction(packages, Join(namespace, ":", package, ""), interface, name, result);
}

#[k::function(partial)]
fn StoreHostFunction(
    packages: k::Term<HostPackages>,
    package: k::Term<string::String>,
    interface: k::Term<string::String>,
    name: k::Term<string::String>,
    result: k::Term<ValueType>,
) -> k::Term<HostPackages>;

k::equations! {
    for StoreHostFunction;
    store_host_function: (Imports::Packages(order, packages), package, interface, name, result) => Imports::Packages(
        RememberName(order, package, map::in_keys(package, packages)),
        map::update(packages, package, ExtendPackage(
            map::get_or_default(packages, package, Package::Interfaces([], map::empty())), interface, name, result)));
}

// Preserve first declaration order so both artifacts have a deterministic layout.
#[k::function(partial)]
fn RememberName(
    names: k::Term<List<string::String>>,
    name: k::Term<string::String>,
    present: k::Term<Bool>,
) -> k::Term<List<string::String>>;

k::equations! {
    for RememberName;
    existing_name: (names, _, true) => names;
    new_name: (names, name, false) => list::concat(names, list::item(name));
}

#[k::function(partial)]
fn ExtendPackage(
    package: k::Term<HostInterfaces>,
    interface: k::Term<string::String>,
    name: k::Term<string::String>,
    result: k::Term<ValueType>,
) -> k::Term<HostInterfaces>;

k::equations! {
    for ExtendPackage;
    extend_package: (Package::Interfaces(order, interfaces), interface, name, result) => Package::Interfaces(
        RememberName(order, interface, map::in_keys(interface, interfaces)),
        map::update(interfaces, interface, ExtendInterface(
            map::get_or_default(interfaces, interface, Interface::Functions([], map::empty())), name, result)));
}

#[k::function(partial)]
fn ExtendInterface(
    interface: k::Term<HostFunctions>,
    name: k::Term<string::String>,
    result: k::Term<ValueType>,
) -> k::Term<HostFunctions>;

k::equations! {
    for ExtendInterface;
    extend_interface: (Interface::Functions(order, functions), name, result) => Interface::Functions(
        RememberName(order, name, map::in_keys(name, functions)), map::update(functions, name, result));
}

#[k::function(partial, internal)]
pub fn RenderHostImports(
    packages: k::Term<HostPackages>,
    format: k::Term<HostImportFormat>,
) -> k::Term<string::String>;

k::equations! {
    for RenderHostImports;
    render_host_imports: (Imports::Packages(order, packages), format) => RenderPackages(packages, order, 0, format);
}

#[k::function(partial)]
fn RenderPackages(
    packages: k::Term<Map<string::String, HostInterfaces>>,
    names: k::Term<List<string::String>>,
    index: k::Term<Int>,
    format: k::Term<HostImportFormat>,
) -> k::Term<string::String>;

k::equations! {
    for RenderPackages;
    #[k::requires(index == list::size(names))]
    emitted_packages: (_, names, index, _) => "";
    #[k::requires(index < list::size(names))]
    render_package: (packages, names, index, format) => string::concat(
        RenderPackage(map::get(packages, list::get(names, index)), list::get(names, index), format),
        RenderPackages(packages, names, index + 1, format));
}

#[k::function(partial)]
fn RenderPackage(
    package: k::Term<HostInterfaces>,
    name: k::Term<string::String>,
    format: k::Term<HostImportFormat>,
) -> k::Term<string::String>;

k::equations! {
    for RenderPackage;
    wit_package: (Package::Interfaces(order, interfaces), name, Format::Packages()) =>
        Join("package ", name, " {\n", string::concat(
            RenderInterfaces(interfaces, order, 0, name, Format::Packages()), "}\n"));
    core_package: (Package::Interfaces(order, interfaces), name, Format::Core()) =>
        RenderInterfaces(interfaces, order, 0, name, Format::Core());
    wit_world: (Package::Interfaces(order, interfaces), name, Format::World()) =>
        RenderInterfaces(interfaces, order, 0, name, Format::World());
}

#[k::function(partial)]
fn RenderInterfaces(
    interfaces: k::Term<Map<string::String, HostFunctions>>,
    names: k::Term<List<string::String>>,
    index: k::Term<Int>,
    package: k::Term<string::String>,
    format: k::Term<HostImportFormat>,
) -> k::Term<string::String>;

k::equations! {
    for RenderInterfaces;
    #[k::requires(index == list::size(names))]
    emitted_interfaces: (_, names, index, _, _) => "";
    #[k::requires(index < list::size(names))]
    render_interface: (interfaces, names, index, package, format) => string::concat(RenderInterface(
        map::get(interfaces, list::get(names, index)), package, list::get(names, index), format),
        RenderInterfaces(interfaces, names, index + 1, package, format));
}

#[k::function(partial)]
fn RenderInterface(
    interface: k::Term<HostFunctions>,
    package: k::Term<string::String>,
    name: k::Term<string::String>,
    format: k::Term<HostImportFormat>,
) -> k::Term<string::String>;

k::equations! {
    for RenderInterface;
    core_interface: (Interface::Functions(order, functions), package, name, Format::Core()) =>
        RenderFunctions(functions, order, 0, Join(package, "/", name, ""), Format::Core());
    wit_world_import: (_, package, name, Format::World()) => Join("  import ", package, "/", string::concat(name, ";\n"));
    wit_package_interface: (Interface::Functions(order, functions), _, name, Format::Packages()) =>
        Join("  interface ", name, " {\n", string::concat(
            RenderFunctions(functions, order, 0, "", Format::Packages()), "  }\n"));
}

#[k::function(partial)]
fn RenderFunctions(
    functions: k::Term<Map<string::String, ValueType>>,
    names: k::Term<List<string::String>>,
    index: k::Term<Int>,
    interface: k::Term<string::String>,
    format: k::Term<HostImportFormat>,
) -> k::Term<string::String>;

k::equations! {
    for RenderFunctions;
    #[k::requires(index == list::size(names))]
    emitted_host_functions: (_, names, index, _, _) => "";
    #[k::requires(index < list::size(names))]
    render_host_function: (functions, names, index, interface, format) => string::concat(
        RenderHostFunction(format, interface, list::get(names, index), map::get(functions, list::get(names, index))),
        RenderFunctions(functions, names, index + 1, interface, format));
}

#[k::function(partial)]
fn RenderHostFunction(
    format: k::Term<HostImportFormat>,
    interface: k::Term<string::String>,
    name: k::Term<string::String>,
    result: k::Term<ValueType>,
) -> k::Term<string::String>;

k::equations! {
    for RenderHostFunction;
    core_host_function: (Format::Core(), interface, name, result) =>
        Join(Join("(import \"", interface, "\" \"", name), "\" (func ", ImportName(interface, name),
            string::concat(WasmValueResult(result), "))"));
    wit_host_function: (Format::Packages(), _, name, result) =>
        Join("    %", name, ": func()", string::concat(WitImportResult(result), ";\n"));
}

#[k::function(partial)]
fn WitImportResult(result: k::Term<ValueType>) -> k::Term<string::String>;

#[k::equation]
fn unit_host_result(
    k::term![WitImportResult(AggregateType::Unit())]: k::Term<string::String>,
) -> k::Term<string::String> {
    ""
}

#[k::equation]
fn scalar_host_result(
    result: PrimitiveType,
    k::term![WitImportResult(result)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(" -> ", WitType(result))
}

#[k::function(partial)]
fn ImportName(
    interface: k::Term<string::String>,
    name: k::Term<string::String>,
) -> k::Term<string::String> {
    Join(
        "$host",
        EncodeName(interface, 0, "_"),
        "z",
        EncodeName(name, 0, "_"),
    )
}

#[k::function(partial, internal)]
pub fn HostImportName(function: k::Term<HostFunction>) -> k::Term<string::String>;

k::equations! {
    for HostImportName;
    wit_import_name: (Function::Wit(namespace, package, interface, name)) =>
        ImportName(Join(namespace, ":", package, string::concat("/", interface)), name);
}
