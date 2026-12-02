//! Resolve WIT names against the signatures supplied by the embedding host.

use crate::names::IdentifierText;
use crate::plan::{Binding, BindingPlace, BoundName};
use crate::types::Expected;
use k::builtin::{Bool, List, Map, list, map, string};
use starstream_syntax::imports::{ImportItem, ImportItems, ModuleDeclaration, PathImportItems};
use starstream_syntax::{SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::host::{HostSignature, Import, Signature, TypedHostImport};

#[k::function(total, internal)]
pub fn WitInterface(
    namespace: k::Term<SourceIdentifier>, package: k::Term<SourceIdentifier>, interface: k::Term<SourceIdentifier>,
) -> k::Term<string::String> {
    string::concat(IdentifierText(namespace), string::concat(":", string::concat(
        IdentifierText(package), string::concat("/", IdentifierText(interface)))))
}

#[k::function(total, internal)]
pub fn WitItem(interface: k::Term<string::String>, imported: k::Term<SourceIdentifier>) -> k::Term<string::String> {
    string::concat(interface, string::concat("#", IdentifierText(imported)))
}

#[k::function(total, internal)]
pub fn RuntimeBindings(
    source: k::Term<SourceProgram>, catalog: k::Term<Map<string::String, HostSignature>>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<Map<SourceIdentifier, Binding>>;

#[k::function(total, internal)]
pub fn SupportsWitImports(
    items: k::Term<PathImportItems>, interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn BindWitImports(
    items: k::Term<PathImportItems>, interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<Map<SourceIdentifier, Binding>>;

#[k::function(partial, internal)]
pub fn BindWitName(
    local: k::Term<SourceIdentifier>, signature: k::Term<HostSignature>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<Map<SourceIdentifier, Binding>>;

k::equations! {
    for RuntimeBindings;
    collect_sequence: (SourceDeclarations::More(head, rest), catalog, bindings) =>
        RuntimeBindings(rest, catalog, RuntimeBindings(head, catalog, bindings));
    #[k::requires(SupportsWitImports(items, WitInterface(namespace, package, interface), catalog))]
    register_imports: (ModuleDeclaration::ImportWit(items, namespace, package, interface), catalog, bindings) =>
        BindWitImports(items, WitInterface(namespace, package, interface), catalog, bindings);
    #[k::equation(owise)]
    other_declaration: (_, _, bindings) => bindings;
}

k::equations! {
    for SupportsWitImports;
    all_items: (ImportItems::More(first, rest), interface, catalog) =>
        SupportsWitImports(first, interface, catalog) && SupportsWitImports(rest, interface, catalog);
    trailing_comma: (ImportItems::WithTrailingComma(item), interface, catalog) =>
        SupportsWitImports(item, interface, catalog);
    named: (ImportItem::Named(name), interface, catalog) => map::in_keys(WitItem(interface, name), catalog);
    aliased: (ImportItem::Aliased(name, _), interface, catalog) => map::in_keys(WitItem(interface, name), catalog);
}

k::equations! {
    for BindWitImports;
    all_items: (ImportItems::More(first, rest), interface, catalog, bindings) =>
        BindWitImports(rest, interface, catalog, BindWitImports(first, interface, catalog, bindings));
    trailing_comma: (ImportItems::WithTrailingComma(item), interface, catalog, bindings) =>
        BindWitImports(item, interface, catalog, bindings);
    named: (ImportItem::Named(name), interface, catalog, bindings) =>
        BindWitName(name, map::get(catalog, WitItem(interface, name)), bindings);
    aliased: (ImportItem::Aliased(name, alias), interface, catalog, bindings) =>
        BindWitName(alias, map::get(catalog, WitItem(interface, name)), bindings);
}

k::equations! {
    for BindWitName;
    #[k::requires(list::size(parameters) == 0)]
    runtime_binding: (local, Signature::Runtime(function, parameters, result), bindings) =>
        map::update(bindings, local,
            BoundName::Bound(BindingPlace::Callable(Callee::Host(function)), Expected::Fixed(result), false));
    #[k::requires(list::size(parameters) != 0)]
    parameterized_host_function: (_, Signature::Runtime(_, parameters, _), bindings) => bindings;
}

#[k::function(partial, internal)]
pub fn TypedWitImports(
    items: k::Term<PathImportItems>, interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<List<TypedHostImport>>;

k::equations! {
    for TypedWitImports;
    all_items: (ImportItems::More(first, rest), interface, catalog) =>
        list::concat(TypedWitImports(first, interface, catalog), TypedWitImports(rest, interface, catalog));
    trailing_comma: (ImportItems::WithTrailingComma(item), interface, catalog) =>
        TypedWitImports(item, interface, catalog);
    named: (ImportItem::Named(name), interface, catalog) =>
        list::item(Import::Import(IdentifierText(name), map::get(catalog, WitItem(interface, name))));
    aliased: (ImportItem::Aliased(name, alias), interface, catalog) =>
        list::item(Import::Import(IdentifierText(alias), map::get(catalog, WitItem(interface, name))));
}
