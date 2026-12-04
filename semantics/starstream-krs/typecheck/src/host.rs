//! Resolve WIT names against the signatures supplied by the embedding host.

use crate::annotations::{DeclaredRecordBinding, DeclaredTypeBinding, TypeNameOccupied};
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::qualified::OwnsNamespace;
use crate::types::Expected;
use k::builtin::{Bool, List, Map, Set, list, map, set, string};
use starstream_syntax::imports::{ImportItem, ImportItems, ModuleDeclaration, PathImportItems};
use starstream_syntax::{SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::effect::EffectName;
use starstream_typed_ast::host::{HostSignature, Import, Signature, TypedHostImport};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { WitPackageScope; }

#[k::constructors(sort = WitPackageScope, result = k::KResult, internal)]
pub enum PackageScope {
    #[k::syntax("#linkedWitPackages({bindings})")]
    Ready { bindings: Map<BindingName, Binding> },
    #[k::syntax("#unknownWitPackage({name})")]
    Unknown { name: string::String },
    #[k::syntax("#duplicateWitPackageAlias({name})")]
    DuplicateAlias { name: string::String },
    #[k::syntax("#namedWitImportFailure({name}, {reason})")]
    NamedFailure { name: string::String, reason: string::String },
}

#[k::function(partial, internal)]
pub fn LinkWitPackageImports(
    source: k::Term<SourceProgram>, catalog: k::Term<Map<string::String, HostSignature>>,
    current: k::Term<WitPackageScope>,
) -> k::Term<WitPackageScope>;

k::equations! {
    for LinkWitPackageImports;
    remaining_wit_package_declarations: (SourceDeclarations::More(head, rest), catalog, current) =>
        LinkWitPackageImports(rest, catalog, LinkWitPackageImports(head, catalog, current));
    standalone_wit_package_namespace: (ModuleDeclaration::ImportWitPackageNamespace(alias, namespace, package), catalog, PackageScope::Ready(scope)) =>
        BindWitPackageAlias(IdentifierText(alias), WitPackageName(namespace, package), catalog, scope);
    standalone_named_wit_import: (ModuleDeclaration::ImportWit(items, namespace, package, interface), catalog, current) =>
        LinkNamedWitImports(items, WitPackageName(namespace, package), IdentifierText(interface), catalog, current);
    #[k::equation(owise)]
    other_wit_package_declaration: (_, _, current) => current;
}

#[k::function(partial, internal)]
pub fn BindWitPackageAlias(
    alias: k::Term<string::String>, package: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<WitPackageScope>;

k::equations! {
    for BindWitPackageAlias;
    #[k::requires(!KnownWitPackage(package))]
    missing_wit_package: (_, package, _, _) => PackageScope::Unknown(package);
    #[k::requires(KnownWitPackage(package) && OwnsNamespace(alias, scope))]
    duplicate_wit_package_alias: (alias, package, _, scope) => PackageScope::DuplicateAlias(alias);
    #[k::requires(KnownWitPackage(package) && !OwnsNamespace(alias, scope))]
    bound_wit_package_namespace: (alias, package, catalog, scope) =>
        PackageScope::Ready(map::update(scope, Qualified::Namespace(alias), BoundName::Namespace(WitPackageBindings(package, catalog))));
}

#[k::function(total, internal)]
pub fn CatalogWithStandardEffects(
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Map<string::String, HostSignature>> {
    map::update(catalog, "starstream:effects/std#TokenReleased", Signature::Effect(
        EffectName::Wit("starstream", "effects", "std", "token-released"),
        list::item(AggregateType::AnyToken()), AggregateType::Unit()))
}

#[k::function(total, internal)]
pub fn WitPackageName(
    namespace: k::Term<SourceIdentifier>, package: k::Term<SourceIdentifier>,
) -> k::Term<string::String> {
    string::concat(IdentifierText(namespace), string::concat(":", IdentifierText(package)))
}

#[k::function(total)]
fn DeclaredWitPackages() -> k::Term<Map<string::String, List<string::String>>> {
    map::update(map::update(map::empty(), "starstream:std",
        list::concat(list::item("cardano"), list::item("ledger"))),
        "starstream:effects", list::item("std"))
}

#[k::function(total, internal)]
pub fn KnownWitPackage(package: k::Term<string::String>) -> k::Term<Bool> {
    map::in_keys(package, DeclaredWitPackages())
}

#[k::function(partial, internal)]
pub fn KnownWitInterface(package: k::Term<string::String>, interface: k::Term<string::String>) -> k::Term<Bool> {
    list::contains(interface, map::get_or_default(DeclaredWitPackages(), package, []))
}

#[k::function(total)]
fn DeclaredWitMembers() -> k::Term<Set<string::String>> {
    set::from_list([
        "starstream:std/cardano#blockHeight",
        "starstream:std/cardano#currentSlot",
        "starstream:std/ledger#PublicKey",
        "starstream:std/ledger#assert_transaction_signed_by",
        "starstream:effects/std#TokenReleased",
    ])
}

#[k::function(total, internal)]
pub fn WitInterface(
    namespace: k::Term<SourceIdentifier>,
    package: k::Term<SourceIdentifier>,
    interface: k::Term<SourceIdentifier>,
) -> k::Term<string::String> {
    PackageInterfaceName(WitPackageName(namespace, package), IdentifierText(interface))
}

#[k::function(total)]
fn PackageInterfaceName(
    package: k::Term<string::String>, interface: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(package, string::concat("/", interface))
}

#[k::function(partial, internal)]
pub fn WitPackageBindings(
    package: k::Term<string::String>, catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Map<BindingName, Binding>> {
    BindPackageInterfaces(map::get(DeclaredWitPackages(), package), package, catalog, map::empty())
}

#[k::function(partial)]
fn BindPackageInterfaces(
    interfaces: k::Term<List<string::String>>, package: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>, bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for BindPackageInterfaces;
    bind_package_interface: ([interface, rest @ ..], package, catalog, bindings) =>
        BindPackageInterfaces(rest, package, catalog, map::update(bindings, Qualified::Namespace(interface),
            BoundName::Namespace(WitNamespaceBindings(WitInterfaceMembers(PackageInterfaceName(package, interface), catalog)))));
    package_interfaces_bound: ([], _, _, bindings) => bindings;
}

#[k::function(partial, internal)]
pub fn TypedWitPackageImports(
    alias: k::Term<string::String>, package: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<List<TypedHostImport>> {
    CollectTypedPackageImports(map::get(DeclaredWitPackages(), package), alias, package, catalog)
}

#[k::function(partial)]
fn CollectTypedPackageImports(
    interfaces: k::Term<List<string::String>>, alias: k::Term<string::String>,
    package: k::Term<string::String>, catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<List<TypedHostImport>>;

k::equations! {
    for CollectTypedPackageImports;
    collect_package_interface: ([interface, rest @ ..], alias, package, catalog) =>
        list::concat(TypedWitNamespaceImports(string::concat(alias, string::concat("::", interface)),
            WitInterfaceMembers(PackageInterfaceName(package, interface), catalog)),
            CollectTypedPackageImports(rest, alias, package, catalog));
    all_package_imports: ([], _, _, _) => [];
}

#[k::function(total, internal)]
pub fn WitItem(
    interface: k::Term<string::String>,
    imported: k::Term<SourceIdentifier>,
) -> k::Term<string::String> {
    string::concat(interface, string::concat("#", IdentifierText(imported)))
}

#[k::function(partial, internal)]
pub fn WitInterfaceMembers(
    interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Map<string::String, HostSignature>> {
    CollectWitInterfaceMembers(map::keys_list(catalog), string::concat(interface, "#"), catalog, map::empty())
}

#[k::function(partial, internal)]
pub fn CollectWitInterfaceMembers(
    keys: k::Term<List<string::String>>, prefix: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    members: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Map<string::String, HostSignature>>;

k::equations! {
    for CollectWitInterfaceMembers;
    #[k::requires(string::find(key, prefix, 0) == 0)]
    interface_member: ([key, rest @ ..], prefix, catalog, members) =>
        CollectWitInterfaceMembers(rest, prefix, catalog, map::update(members,
            string::substr(key, string::length(prefix), string::length(key)), map::get(catalog, key)));
    #[k::requires(string::find(key, prefix, 0) != 0)]
    other_interface_member: ([key, rest @ ..], prefix, catalog, members) =>
        CollectWitInterfaceMembers(rest, prefix, catalog, members);
    interface_members_complete: ([], _, _, members) => members;
}

#[k::function(partial, internal)]
pub fn WitNamespaceBindings(
    signatures: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Map<BindingName, Binding>> {
    BindWitMembers(map::keys_list(signatures), signatures, map::empty())
}

#[k::function(partial, internal)]
pub fn BindWitMembers(
    keys: k::Term<List<string::String>>, signatures: k::Term<Map<string::String, HostSignature>>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(total, internal)]
pub fn BindWitMember(
    name: k::Term<string::String>, declared_name: k::Term<string::String>, signature: k::Term<HostSignature>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn TypedWitNamespaceImports(
    alias: k::Term<string::String>, signatures: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<List<TypedHostImport>> {
    CollectTypedNamespaceImports(alias, map::keys_list(signatures), signatures)
}

#[k::function(partial, internal)]
pub fn CollectTypedNamespaceImports(
    alias: k::Term<string::String>, keys: k::Term<List<string::String>>,
    signatures: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<List<TypedHostImport>>;

k::equations! {
    for BindWitMembers;
    bind_member: ([name, rest @ ..], signatures, bindings) =>
        BindWitMembers(rest, signatures, BindWitMember(name, name, map::get(signatures, name), bindings));
    bind_members_complete: ([], _, bindings) => bindings;
}

k::equations! {
    for BindWitMember;
    namespace_type_member: (name, declared_name, Signature::Type(_, _, ty), bindings) =>
        map::update(bindings, Qualified::Type(name), WitTypeBinding(declared_name, ty));
    namespace_runtime_member: (name, _, Signature::Runtime(function, parameters, result), bindings) =>
        map::update(bindings, name,
            BoundName::Bound(BindingPlace::Function(Callee::Host(function), parameters), Expected::Fixed(result), false));
    namespace_effect_member: (name, _, Signature::Effect(effect, parameters, result), bindings) =>
        map::update(bindings, name,
            BoundName::Bound(BindingPlace::Effect(effect, parameters), Expected::Fixed(result), false));
}

#[k::function(total)]
fn WitTypeBinding(name: k::Term<string::String>, ty: k::Term<ValueType>) -> k::Term<Binding>;

k::equations! {
    for WitTypeBinding;
    declared_wit_record: (name, AggregateType::Record(fields)) => DeclaredRecordBinding(name, fields);
    #[k::equation(owise)]
    structural_wit_type: (_, ty) => DeclaredTypeBinding(ty);
}

k::equations! {
    for CollectTypedNamespaceImports;
    typed_namespace_member: (alias, [name, rest @ ..], signatures) =>
        list::concat(list::item(Import::Import(string::concat(alias, string::concat("::", name)),
            map::get(signatures, name))), CollectTypedNamespaceImports(alias, rest, signatures));
    typed_namespace_members_complete: (_, [], _) => [];
}

#[k::function(total, internal)]
pub fn SupportsWitImports(
    items: k::Term<PathImportItems>,
    interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<Bool> {
    WitItemsIn(items, interface, map::keys(catalog))
}

#[k::function(total, internal)]
pub fn KnownWitImports(items: k::Term<PathImportItems>, interface: k::Term<string::String>) -> k::Term<Bool> {
    WitItemsIn(items, interface, DeclaredWitMembers())
}

#[k::function(total)]
fn WitItemsIn(
    items: k::Term<PathImportItems>, interface: k::Term<string::String>, members: k::Term<Set<string::String>>,
) -> k::Term<Bool>;

k::equations! {
    for WitItemsIn;
    all_items: (ImportItems::More(first, rest), interface, members) =>
        WitItemsIn(first, interface, members) && WitItemsIn(rest, interface, members);
    trailing_comma: (ImportItems::WithTrailingComma(item), interface, members) =>
        WitItemsIn(item, interface, members);
    named: (ImportItem::Named(name), interface, members) => set::contains(WitItem(interface, name), members);
    aliased: (ImportItem::Aliased(name, _), interface, members) => set::contains(WitItem(interface, name), members);
}

#[k::function(partial, internal)]
pub fn LinkNamedWitImports(
    items: k::Term<PathImportItems>, package: k::Term<string::String>, interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>, current: k::Term<WitPackageScope>,
) -> k::Term<WitPackageScope>;

#[k::function(partial)]
fn LinkWitImportItems(
    items: k::Term<PathImportItems>, interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>, current: k::Term<WitPackageScope>,
) -> k::Term<WitPackageScope>;

#[k::function(partial)]
fn LinkNamedWitItem(
    imported: k::Term<SourceIdentifier>, local: k::Term<SourceIdentifier>, interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>, current: k::Term<WitPackageScope>,
) -> k::Term<WitPackageScope>;

k::equations! {
    for LinkNamedWitImports;
    #[k::requires(!KnownWitPackage(package))]
    missing_named_wit_package: (_, package, _, _, PackageScope::Ready(_)) => PackageScope::Unknown(package);
    #[k::requires(KnownWitPackage(package) && !KnownWitInterface(package, interface))]
    missing_named_wit_interface: (_, package, interface, _, PackageScope::Ready(_)) =>
        PackageScope::NamedFailure(interface, "unknown-import-interface");
    #[k::requires(KnownWitPackage(package) && KnownWitInterface(package, interface))]
    known_named_wit_interface: (items, package, interface, catalog, scope @ PackageScope::Ready(_)) =>
        LinkWitImportItems(items, PackageInterfaceName(package, interface), catalog, scope);
    #[k::equation(owise)]
    earlier_named_wit_import_error: (_, _, _, _, current) => current;
}

k::equations! {
    for LinkWitImportItems;
    next_named_wit_item: (ImportItems::More(first, rest), interface, catalog, current) =>
        LinkWitImportItems(rest, interface, catalog, LinkWitImportItems(first, interface, catalog, current));
    trailing_named_wit_item: (ImportItems::WithTrailingComma(item), interface, catalog, current) =>
        LinkWitImportItems(item, interface, catalog, current);
    named_wit_item: (ImportItem::Named(name), interface, catalog, current) =>
        LinkNamedWitItem(name, name, interface, catalog, current);
    renamed_wit_item: (ImportItem::Aliased(name, local), interface, catalog, current) =>
        LinkNamedWitItem(name, local, interface, catalog, current);
}

k::equations! {
    for LinkNamedWitItem;
    #[k::requires(!set::contains(WitItem(interface, imported), DeclaredWitMembers()))]
    unknown_named_wit_item: (imported, _, interface, _, PackageScope::Ready(_)) =>
        PackageScope::NamedFailure(IdentifierText(imported), "unknown-import-function");
    #[k::requires(set::contains(WitItem(interface, imported), DeclaredWitMembers()) && !map::in_keys(WitItem(interface, imported), catalog))]
    unavailable_named_wit_item: (imported, _, interface, catalog, PackageScope::Ready(_)) =>
        PackageScope::NamedFailure(IdentifierText(imported), "wit-import");
    #[k::requires(set::contains(WitItem(interface, imported), DeclaredWitMembers()) && map::in_keys(WitItem(interface, imported), catalog))]
    available_named_wit_item: (imported, local, interface, catalog, PackageScope::Ready(scope)) =>
        BindAvailableWitName(IdentifierText(local), IdentifierText(imported), map::get(catalog, WitItem(interface, imported)), scope);
    #[k::equation(owise)]
    earlier_named_wit_item_error: (_, _, _, _, current) => current;
}

#[k::function(total)]
fn BindAvailableWitName(
    name: k::Term<string::String>, declared_name: k::Term<string::String>, signature: k::Term<HostSignature>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<WitPackageScope> {
    if WitNameOccupied(name, signature, scope) {
        PackageScope::NamedFailure(name, WitCollisionReason(signature))
    } else {
        PackageScope::Ready(BindWitMember(name, declared_name, signature, scope))
    }
}

#[k::function(total)]
fn WitNameOccupied(
    name: k::Term<string::String>, signature: k::Term<HostSignature>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool>;

k::equations! {
    for WitNameOccupied;
    wit_type_name: (name, Signature::Type(_, _, _), scope) => TypeNameOccupied(name, scope);
    #[k::equation(owise)]
    wit_value_name: (name, _, scope) => map::in_keys(name, scope) || map::in_keys(Qualified::Event(name), scope);
}

#[k::function(total)]
fn WitCollisionReason(signature: k::Term<HostSignature>) -> k::Term<string::String>;

k::equations! {
    for WitCollisionReason;
    wit_type_collision: (Signature::Type(_, _, _)) => "type-already-defined";
    #[k::equation(owise)]
    wit_value_collision: (_) => "duplicate-import-binding";
}

#[k::function(total, internal)]
pub fn NamedWitOutcome(reason: k::Term<string::String>) -> k::Term<string::String> {
    if string::eq(reason, "wit-import") || string::eq(reason, "wit-interface-unavailable") {
        "unsupported"
    } else {
        "rejected"
    }
}

#[k::function(total, internal)]
pub fn IsRuntimeCallee(callee: k::Term<starstream_typed_ast::call::CallTarget>) -> k::Term<Bool>;

k::equations! {
    for IsRuntimeCallee;
    wit_function: (Callee::Host(_)) => true;
    #[k::equation(owise)]
    other_callee: (_) => false;
}

#[k::function(partial, internal)]
pub fn TypedWitImports(
    items: k::Term<PathImportItems>,
    interface: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
) -> k::Term<List<TypedHostImport>>;

k::equations! {
    for TypedWitImports;
    typed_wit_imports_all_items: (ImportItems::More(first, rest), interface, catalog) =>
        list::concat(TypedWitImports(first, interface, catalog), TypedWitImports(rest, interface, catalog));
    typed_wit_imports_trailing_comma: (ImportItems::WithTrailingComma(item), interface, catalog) =>
        TypedWitImports(item, interface, catalog);
    typed_wit_imports_named: (ImportItem::Named(name), interface, catalog) =>
        list::item(Import::Import(IdentifierText(name), map::get(catalog, WitItem(interface, name))));
    typed_wit_imports_aliased: (ImportItem::Aliased(name, alias), interface, catalog) =>
        list::item(Import::Import(IdentifierText(alias), map::get(catalog, WitItem(interface, name))));
}
