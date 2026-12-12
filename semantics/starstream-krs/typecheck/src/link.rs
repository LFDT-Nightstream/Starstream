//! Resolve source import occurrences against dependency-ordered declarations.

use crate::annotations::TypeNameOccupied;
use crate::calls::ValueNameOccupied;
use crate::host::{
    BindWitPackageAlias, LinkNamedWitImports, PackageScope, WitInterface, WitInterfaceMembers,
    WitNamespaceBindings, WitPackageName, WitPackageScope,
};
use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::qualified::{IsEnumType, OccupiesTypeNamespace, OwnsNamespace};
use crate::types::{Expected, RecordFieldLayout, Resolved, TypeRef, Types};
use k::builtin::{Bool, List, Map, kequal, list, map, set, string};
use starstream_syntax::aggregate::Aggregate;
use starstream_syntax::imports::{ImportItem, ImportItems, ModuleDeclaration, PathImportItems};
use starstream_syntax::{SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::call::{DeclarationId, Origin};
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::module_graph::{CheckedImport, Import};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { ImportCheck; ModuleDeclarations; ModuleLinkIssue; }

#[k::constructors(sort = ModuleLinkIssue, result = k::KResult, internal)]
pub enum LinkIssue {
    #[k::syntax("#otherModuleLinkIssue({reason})")]
    Other { reason: string::String },
    #[k::syntax("#missingModuleExport({name})")]
    UnknownImportName { name: string::String },
    #[k::syntax("#missingWitExport({name})")]
    UnknownWitImportName { name: string::String },
    #[k::syntax("#moduleNamespaceAlreadyDefined({name})")]
    NamespaceAlreadyDefined { name: string::String },
    #[k::syntax("#moduleImportBindingAlreadyDefined({name})")]
    ImportBindingAlreadyDefined { name: string::String },
    #[k::syntax("#moduleTypeAlreadyDefined({name})")]
    TypeAlreadyDefined { name: string::String },
}

#[k::function(total, internal)]
pub fn LinkIssueReason(issue: k::Term<ModuleLinkIssue>) -> k::Term<string::String>;

k::equations! {
    for LinkIssueReason;
    other_issue: (LinkIssue::Other(reason)) => reason;
    missing_export_link_reason: (LinkIssue::UnknownImportName(_)) => "unknown-imported-declaration";
    missing_wit_export_link_reason: (LinkIssue::UnknownWitImportName(_)) => "unknown-import-function";
    namespace_link_reason: (LinkIssue::NamespaceAlreadyDefined(_)) => "duplicate-module-namespace";
    duplicate_import_binding: (LinkIssue::ImportBindingAlreadyDefined(_)) => "duplicate-import-binding";
    duplicate_type: (LinkIssue::TypeAlreadyDefined(_)) => "type-already-defined";
}

#[k::constructors(sort = ModuleDeclarations, result = k::KResult, internal)]
pub enum Published {
    #[k::syntax("#moduleDeclarations({bindings}, {callables}, {nominal})")]
    Exports {
        bindings: Map<BindingName, Binding>,
        callables: List<string::String>,
        nominal: Map<BindingName, Binding>,
    },
}

#[k::function(partial, internal)]
pub fn ExportLocalTypes(
    source: k::Term<SourceProgram>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

#[k::function(partial, internal)]
pub fn ExportLocalType(
    name: k::Term<string::String>,
    types: k::Term<Map<string::String, ValueType>>,
    scope: k::Term<Map<BindingName, Binding>>,
    exports: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for ExportLocalTypes;
    local_declarations: (SourceDeclarations::More(head, rest), types, scope, exports) =>
        ExportLocalTypes(rest, types, scope, ExportLocalTypes(head, types, scope, exports));
    record_declaration: (Aggregate::Struct(name, _), types, scope, exports) =>
        ExportLocalType(IdentifierText(name), types, scope, exports);
    empty_record_declaration: (Aggregate::EmptyStruct(name), types, scope, exports) =>
        ExportLocalType(IdentifierText(name), types, scope, exports);
    enum_declaration: (Aggregate::Enum(name, _), types, scope, exports) =>
        ExportLocalType(IdentifierText(name), types, scope, exports);
    empty_enum_declaration: (Aggregate::EmptyEnum(name), types, scope, exports) =>
        ExportLocalType(IdentifierText(name), types, scope, exports);
    #[k::equation(owise)]
    only_local_types: (_, _, _, exports) => exports;
}

k::equations! {
    for ExportLocalType;
    #[k::requires(map::in_keys(name, types))]
    registered_type: (name, types, scope, exports) =>
        map::update(exports, Qualified::Type(name),
            FindBinding(scope, Qualified::Type(name)));
    #[k::requires(!map::in_keys(name, types))]
    unregistered_type: (name, types, _, exports) => exports;
}

#[k::constructors(sort = ImportCheck, result = k::KResult, internal)]
pub enum Linked {
    #[k::syntax("#linkedImports({scope}, {imports}, {nominal})")]
    Ready {
        scope: Map<BindingName, Binding>,
        imports: List<CheckedImport>,
        nominal: Map<BindingName, Binding>,
    },
    #[k::syntax("#invalidImport({issue})")]
    Rejected { issue: ModuleLinkIssue },
}

#[k::function(partial, internal)]
pub fn LinkImports(
    source: k::Term<SourceProgram>,
    edges: k::Term<Map<string::String, string::String>>,
    modules: k::Term<Map<string::String, ModuleDeclarations>>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkImports;
    remaining_declarations: (SourceDeclarations::More(head, rest), edges, modules, catalog, current) =>
        LinkImports(rest, edges, modules, catalog, LinkImports(head, edges, modules, catalog, current));
    #[k::requires(map::in_keys(path, edges))]
    named_import: (ModuleDeclaration::ImportNames(items, path), edges, modules, _, current) =>
        LinkImportModule(items, map::get(edges, path), modules, current);
    #[k::requires(!map::in_keys(path, edges))]
    missing_edge: (ModuleDeclaration::ImportNames(_, path), edges, _, _, Linked::Ready(_, _, _)) =>
        Linked::Rejected(LinkIssue::Other("unresolved-module-import"));
    #[k::requires(map::in_keys(path, edges))]
    namespace_import: (ModuleDeclaration::ImportNamespace(alias, path), edges, modules, _, current) =>
        LinkNamespaceModule(IdentifierText(alias), map::get(edges, path), modules, current);
    #[k::requires(!map::in_keys(path, edges))]
    namespace_missing_edge: (ModuleDeclaration::ImportNamespace(_, path), edges, _, _, Linked::Ready(_, _, _)) =>
        Linked::Rejected(LinkIssue::Other("unresolved-module-import"));
    named_wit_import: (ModuleDeclaration::ImportWit(items, namespace, package, interface), _, _, catalog, Linked::Ready(scope, imports, nominal)) =>
        PackageImportLink(LinkNamedWitImports(items, WitPackageName(namespace, package), IdentifierText(interface), catalog,
            PackageScope::Ready(scope)), imports, nominal);
    wit_package_namespace_import: (ModuleDeclaration::ImportWitPackageNamespace(alias, namespace, package),
        _, _, catalog, current) =>
        LinkWitPackageNamespace(IdentifierText(alias), WitPackageName(namespace, package), catalog, current);
    wit_namespace_import: (ModuleDeclaration::ImportWitInterfaceNamespace(alias, namespace, package, interface),
        _, _, catalog, current) => LinkWitNamespace(IdentifierText(alias),
            WitInterfaceMembers(WitInterface(namespace, package, interface), catalog), current);
    #[k::equation(owise)]
    other_declaration: (_, _, _, _, current) => current;
}

#[k::function(partial)]
fn LinkWitPackageNamespace(
    alias: k::Term<string::String>,
    package: k::Term<string::String>,
    catalog: k::Term<Map<string::String, HostSignature>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

#[k::function(total)]
fn PackageImportLink(
    linked: k::Term<WitPackageScope>,
    imports: k::Term<List<CheckedImport>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkWitPackageNamespace;
    prior_wit_package_error: (_, _, _, Linked::Rejected(issue)) => Linked::Rejected(issue);
    link_wit_package: (alias, package, catalog, Linked::Ready(scope, imports, nominal)) =>
        PackageImportLink(BindWitPackageAlias(alias, package, catalog, scope), imports, nominal);
}

k::equations! {
    for PackageImportLink;
    linked_wit_package: (PackageScope::Ready(scope), imports, nominal) => Linked::Ready(scope, imports, nominal);
    unknown_wit_package: (PackageScope::Unknown(_), _, _) => Linked::Rejected(LinkIssue::Other("unknown-import-package"));
    duplicate_wit_package: (PackageScope::DuplicateAlias(alias), _, _) => Linked::Rejected(LinkIssue::NamespaceAlreadyDefined(alias));
    failed_named_wit_link: (PackageScope::NamedFailure(name, reason), _, _) => Linked::Rejected(NamedWitLinkIssue(name, reason));
}

#[k::function(total)]
fn NamedWitLinkIssue(
    name: k::Term<string::String>,
    reason: k::Term<string::String>,
) -> k::Term<ModuleLinkIssue>;

k::equations! {
    for NamedWitLinkIssue;
    missing_wit_name_issue: (name, "unknown-import-function") => LinkIssue::UnknownWitImportName(name);
    duplicate_wit_type_issue: (name, "type-already-defined") => LinkIssue::TypeAlreadyDefined(name);
    duplicate_wit_value_issue: (name, "duplicate-import-binding") => LinkIssue::ImportBindingAlreadyDefined(name);
    #[k::equation(owise)]
    other_named_wit_issue: (_, reason) => LinkIssue::Other(reason);
}

#[k::function(partial, internal)]
pub fn LinkWitNamespace(
    alias: k::Term<string::String>,
    signatures: k::Term<Map<string::String, HostSignature>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkWitNamespace;
    prior_wit_namespace_error: (_, _, Linked::Rejected(issue)) => Linked::Rejected(issue);
    #[k::requires(map::size(signatures) == 0)]
    missing_wit_namespace: (_, signatures, Linked::Ready(_, _, _)) =>
        Linked::Rejected(LinkIssue::Other("wit-interface-unavailable"));
    #[k::requires(map::size(signatures) > 0 && OwnsNamespace(alias, scope))]
    duplicate_wit_namespace: (alias, signatures, Linked::Ready(scope, _, _)) =>
        Linked::Rejected(LinkIssue::NamespaceAlreadyDefined(alias));
    #[k::equation(owise)]
    linked_wit_namespace: (alias, signatures, Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, Qualified::Namespace(alias),
            BoundName::Namespace(WitNamespaceBindings(signatures))), imports, nominal);
}

#[k::function(partial, internal)]
pub fn LinkImportModule(
    items: k::Term<PathImportItems>,
    target: k::Term<string::String>,
    modules: k::Term<Map<string::String, ModuleDeclarations>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkImportModule;
    prior_rejection: (_, _, _, Linked::Rejected(reason)) => Linked::Rejected(reason);
    #[k::requires(map::in_keys(target, modules))]
    available_module: (items, target, modules, current @ Linked::Ready(_, _, _)) =>
        LinkNamedImports(items, map::get(modules, target), current);
    #[k::equation(owise)]
    unavailable_module: (_, _, _, Linked::Ready(_, _, _)) => Linked::Rejected(LinkIssue::Other("module-dependency-order"));
}

#[k::function(partial, internal)]
pub fn LinkNamedImports(
    items: k::Term<PathImportItems>,
    declarations: k::Term<ModuleDeclarations>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkNamedImports;
    named_exports: (items, Published::Exports(bindings, _, imported_nominal), Linked::Ready(scope, imports, nominal)) =>
        LinkImportedNames(items, bindings, Linked::Ready(map::update_all(scope, imported_nominal), imports, map::update_all(nominal, imported_nominal)));
    failed_named_exports: (_, _, failure @ Linked::Rejected(_)) => failure;
}

#[k::function(partial, internal)]
pub fn LinkNamespaceModule(
    alias: k::Term<string::String>,
    target: k::Term<string::String>,
    modules: k::Term<Map<string::String, ModuleDeclarations>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkNamespaceModule;
    failed_namespace_import: (_, _, _, Linked::Rejected(reason)) => Linked::Rejected(reason);
    #[k::requires(OwnsNamespace(alias, scope))]
    duplicate_namespace: (alias, _, _, Linked::Ready(scope, _, _)) => Linked::Rejected(LinkIssue::NamespaceAlreadyDefined(alias));
    #[k::requires(!OwnsNamespace(alias, scope) && map::in_keys(target, modules))]
    available_namespace: (alias, target, modules, Linked::Ready(scope, imports, nominal)) =>
        BindNamespace(alias, map::get(modules, target), scope, imports, nominal);
    #[k::equation(owise)]
    unavailable_namespace: (_, _, _, Linked::Ready(_, _, _)) => Linked::Rejected(LinkIssue::Other("module-dependency-order"));
}

#[k::function(partial, internal)]
pub fn BindNamespace(
    alias: k::Term<string::String>,
    declarations: k::Term<ModuleDeclarations>,
    scope: k::Term<Map<BindingName, Binding>>,
    imports: k::Term<List<CheckedImport>>,
    nominal: k::Term<Map<BindingName, Binding>>,
) -> k::Term<ImportCheck>;

k::equations! {
    for BindNamespace;
    publish_namespace: (alias, Published::Exports(exports, names, imported_nominal), scope, imports, nominal) =>
        Linked::Ready(map::update_all(
            map::update(scope, Qualified::Namespace(alias), BoundName::Namespace(exports)), imported_nominal),
            NamespaceImports(alias, names, exports, imports), map::update_all(nominal, imported_nominal));
}

#[k::function(partial, internal)]
pub fn NamespaceImports(
    alias: k::Term<string::String>,
    names: k::Term<List<string::String>>,
    exports: k::Term<Map<BindingName, Binding>>,
    imports: k::Term<List<CheckedImport>>,
) -> k::Term<List<CheckedImport>>;

k::equations! {
    for NamespaceImports;
    next_namespace_member: (alias, [name, rest @ ..], exports, imports) =>
        NamespaceImports(alias, rest, exports, PublishNamespaceMember(
            string::concat(alias, string::concat("::", name)), FindBinding(exports, name), imports));
    all_namespace_members: (_, [], _, imports) => imports;
}

#[k::function(partial)]
fn PreludeImportLayout(result: k::Term<TypeRef>) -> k::Term<ValueType> {
    Resolved(result, Types::Substitution(map::empty(), set::empty()))
}

#[k::function(partial, internal)]
pub fn PublishNamespaceMember(
    qualified_name: k::Term<string::String>,
    binding: k::Term<Binding>,
    imports: k::Term<List<CheckedImport>>,
) -> k::Term<List<CheckedImport>>;

k::equations! {
    for PublishNamespaceMember;
    checked_namespace_member: (name, BoundName::Bound(BindingPlace::Function(callee, parameters), Expected::Fixed(result), false), imports) =>
        list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), name, callee, parameters, result, [])));
    checked_namespace_member_named_record: (name,
        BoundName::Bound(BindingPlace::Function(callee, parameters), Expected::NamedRecord(_, fields), false), imports) =>
        list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), name,
            callee, parameters, AggregateType::Record(RecordFieldLayout(fields)), [])));
    checked_namespace_member_declared_enum: (name,
        BoundName::Bound(BindingPlace::Function(callee, parameters), Expected::DeclaredEnum(_, layout, _), false), imports) =>
        list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), name, callee, parameters, layout, [])));
    checked_namespace_member_prelude: (name,
        BoundName::Bound(BindingPlace::Function(callee, parameters), result @ Expected::PreludeEnum(_, _), false), imports) =>
        list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), name, callee, parameters, PreludeImportLayout(result), [])));
    #[k::equation(owise)]
    omit_non_callable: (_, _, imports) => imports;
}

#[k::function(partial, internal)]
pub fn LinkImportedNames(
    items: k::Term<PathImportItems>,
    declarations: k::Term<Map<BindingName, Binding>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkImportedNames;
    remaining_names: (ImportItems::More(first, rest), declarations, current) =>
        LinkImportedNames(rest, declarations, LinkImportedNames(first, declarations, current));
    trailing_name: (ImportItems::WithTrailingComma(item), declarations, current) =>
        LinkImportedNames(item, declarations, current);
    import_name: (ImportItem::Named(name), declarations, current) =>
        LinkNamedDeclaration(name, name, FindExportedValue(IdentifierText(name), declarations),
            FindExportedType(IdentifierText(name), declarations), declarations, current);
    aliased_import: (ImportItem::Aliased(name, alias), declarations, current) =>
        LinkNamedDeclaration(name, alias, FindExportedValue(IdentifierText(name), declarations),
            FindExportedType(IdentifierText(name), declarations), declarations, current);
}

#[k::function(partial, internal)]
pub fn FindExportedValue(
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding> {
    if map::in_keys(name, scope) {
        FindBinding(scope, name)
    } else {
        FindBinding(scope, Qualified::Event(name))
    }
}

#[k::function(partial, internal)]
pub fn FindExportedType(
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding> {
    crate::annotations::SourceTypeBinding(name, scope)
}

#[k::function(partial, internal)]
pub fn LinkNamedDeclaration(
    exported: k::Term<SourceIdentifier>,
    local: k::Term<SourceIdentifier>,
    value: k::Term<Binding>,
    ty: k::Term<Binding>,
    declarations: k::Term<Map<BindingName, Binding>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkNamedDeclaration;
    #[k::requires(kequal::eq(value, BoundName::Missing()))]
    named_utxo: (_, local, value, BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Resource(owner)), _), declarations, current) =>
        LinkResourceImport(IdentifierText(local), AggregateType::Resource(owner), owner, declarations, current);
    #[k::requires(!kequal::eq(value, BoundName::Missing()))]
    named_utxo_and_callable: (_, local, value, BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Resource(owner)), _), declarations, current) =>
        LinkResourceImport(IdentifierText(local), AggregateType::Resource(owner), owner, declarations, LinkImportName(local, value, current));
    named_token: (_, local, BoundName::Missing(),
        BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::ConcreteToken(owner)), _), declarations, current) =>
        LinkResourceImport(IdentifierText(local), AggregateType::ConcreteToken(owner), owner, declarations, current);
    #[k::requires(!kequal::eq(value, BoundName::Missing()))]
    named_token_and_value: (_, local, value,
        BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::ConcreteToken(owner)), _), declarations, current) =>
        LinkResourceImport(IdentifierText(local), AggregateType::ConcreteToken(owner), owner, declarations,
            LinkImportName(local, value, current));
    #[k::requires(IsEnumType(ty))]
    named_enum: (_, local, BoundName::Missing(), ty, declarations, current) =>
        LinkDeclaredType(IdentifierText(local), ty, declarations, current);
    #[k::requires(IsEnumType(ty) && !kequal::eq(value, BoundName::Missing()) && TypeNameOccupied(IdentifierText(local), scope))]
    named_enum_duplicate_type: (_, local, value, ty, declarations, current @ Linked::Ready(scope, _, _)) =>
        LinkDeclaredType(IdentifierText(local), ty, declarations, current);
    #[k::requires(IsEnumType(ty) && !kequal::eq(value, BoundName::Missing()) && !TypeNameOccupied(IdentifierText(local), scope))]
    named_enum_and_value: (_, local, value, ty, declarations, current @ Linked::Ready(scope, _, _)) =>
        LinkDeclaredType(IdentifierText(local), ty, declarations, LinkImportName(local, value, current));
    named_record: (_, local, BoundName::Missing(),
        ty @ BoundName::Bound(BindingPlace::RecordDeclaration(_, _), Expected::NamedRecord(_, _), _), declarations, current) =>
        LinkDeclaredType(IdentifierText(local), ty, declarations, current);
    #[k::requires(!kequal::eq(value, BoundName::Missing()))]
    named_record_and_callable: (_, local, value,
        ty @ BoundName::Bound(BindingPlace::RecordDeclaration(_, _), Expected::NamedRecord(_, _), _), declarations, current) =>
        LinkImportName(local, value, LinkDeclaredType(IdentifierText(local), ty, declarations, current));
    named_abi: (_, local, BoundName::Missing(),
        abi @ BoundName::Bound(BindingPlace::AbiDeclaration(_), _, _), declarations, current) =>
        LinkDeclaredType(IdentifierText(local), abi, declarations, current);
    #[k::requires(!kequal::eq(value, BoundName::Missing()))]
    named_abi_and_callable: (_, local, value,
        abi @ BoundName::Bound(BindingPlace::AbiDeclaration(_), _, _), declarations, current) =>
        LinkImportName(local, value, LinkDeclaredType(IdentifierText(local), abi, declarations, current));
    missing_export: (exported, _, BoundName::Missing(), BoundName::Missing(), _, Linked::Ready(_, _, _)) =>
        Linked::Rejected(LinkIssue::UnknownImportName(IdentifierText(exported)));
    #[k::equation(owise)]
    named_callable: (_, local, value, _, _, current) => LinkImportName(local, value, current);
}

#[k::function(partial, internal)]
pub fn LinkDeclaredType(
    name: k::Term<string::String>,
    ty: k::Term<Binding>,
    declarations: k::Term<Map<BindingName, Binding>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkDeclaredType;
    prior_type_import_error: (_, _, _, Linked::Rejected(issue)) => Linked::Rejected(issue);
    #[k::requires(TypeNameOccupied(name, scope))]
    duplicate_declared_type: (name, _, _, Linked::Ready(scope, _, _)) => Linked::Rejected(LinkIssue::TypeAlreadyDefined(name));
    #[k::requires(!TypeNameOccupied(name, scope) && TypeNamespaceCollision(name, ty, declarations, scope))]
    duplicate_enum_namespace: (name, ty, declarations, Linked::Ready(scope, _, _)) =>
        Linked::Rejected(LinkIssue::NamespaceAlreadyDefined(name));
    #[k::requires(!TypeNameOccupied(name, scope) && !TypeNamespaceCollision(name, ty, declarations, scope))]
    linked_declared_type: (name, ty, declarations, Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(RegisterLinkedSourceType(name, ty, declarations, scope), imports, nominal);
}

#[k::function(partial, internal)]
pub fn RegisterLinkedSourceType(
    name: k::Term<string::String>,
    ty: k::Term<Binding>,
    declarations: k::Term<Map<BindingName, Binding>>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for RegisterLinkedSourceType;
    imported_abi: (name, BoundName::Bound(BindingPlace::AbiDeclaration(methods),
        Expected::Fixed(AggregateType::Abi(declaration)), _), _, scope) =>
        crate::abi::RegisterAbi(methods, declaration, name, scope);
    imported_enum_type: (name, ty @ BoundName::Bound(BindingPlace::EnumDeclaration(owner), _, _), declarations, scope) =>
        LinkConstructorNamespace(owner, declarations, map::update(scope, Qualified::Type(name), ty));
    #[k::equation(owise)]
    imported_type: (name, ty, _, scope) => map::update(scope, ImportedTypeKey(name, ty), ty);
}

#[k::function(partial)]
fn LinkConstructorNamespace(
    owner: k::Term<DeclarationId>,
    declarations: k::Term<Map<BindingName, Binding>>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    if map::in_keys(Qualified::ConstructorNamespace(owner), declarations) {
        map::update(
            scope,
            Qualified::ConstructorNamespace(owner),
            map::get(declarations, Qualified::ConstructorNamespace(owner)),
        )
    } else {
        scope
    }
}

#[k::function(total, internal)]
pub fn ImportedTypeKey(name: k::Term<string::String>, ty: k::Term<Binding>)
-> k::Term<BindingName>;

k::equations! {
    for ImportedTypeKey;
    abi_slot: (name, BoundName::Bound(BindingPlace::AbiDeclaration(_), _, _)) => Qualified::Abi(name);
    #[k::equation(owise)]
    ordinary_type_slot: (name, _) => Qualified::Type(name);
}

#[k::function(partial, internal)]
pub fn TypeNamespaceCollision(
    name: k::Term<string::String>,
    ty: k::Term<Binding>,
    declarations: k::Term<Map<BindingName, Binding>>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    CheckImportedTypeNamespace(OccupiesTypeNamespace(ty, declarations), name, scope)
}

#[k::function(partial)]
fn CheckImportedTypeNamespace(
    occupies_namespace: k::Term<Bool>,
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool>;

k::equations! {
    for CheckImportedTypeNamespace;
    import_type_does_not_occupy_namespace: (false, _, _) => false;
    check_imported_type_namespace: (true, name, scope) => OwnsNamespace(name, scope);
}

#[k::function(partial, internal)]
pub fn LinkResourceImport(
    local: k::Term<string::String>,
    ty: k::Term<ValueType>,
    owner: k::Term<DeclarationId>,
    declarations: k::Term<Map<BindingName, Binding>>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkResourceImport;
    earlier_import_error: (_, _, _, _, Linked::Rejected(reason)) => Linked::Rejected(reason);
    #[k::requires(TypeNameOccupied(local, scope))]
    duplicate_resource_type: (local, _, _, _, Linked::Ready(scope, _, _)) => Linked::Rejected(LinkIssue::TypeAlreadyDefined(local));
    #[k::requires(!TypeNameOccupied(local, scope) && ResourceNamespaceCollision(local, owner, declarations, scope))]
    duplicate_resource_namespace: (local, _, owner, declarations, Linked::Ready(scope, _, _)) =>
        Linked::Rejected(LinkIssue::NamespaceAlreadyDefined(local));
    #[k::equation(owise)]
    linked_resource: (local, ty, owner, declarations, Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(LinkConstructorNamespace(owner, declarations,
            map::update(scope, Qualified::Type(local), BoundName::Bound(
                BindingPlace::Type(), Expected::Fixed(ty), false))), imports, nominal);
}

#[k::function(partial)]
fn ResourceNamespaceCollision(
    local: k::Term<string::String>,
    owner: k::Term<DeclarationId>,
    declarations: k::Term<Map<BindingName, Binding>>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    CheckImportedTypeNamespace(
        map::in_keys(Qualified::ConstructorNamespace(owner), declarations),
        local,
        scope,
    )
}

#[k::function(partial, internal)]
pub fn LinkImportName(
    local: k::Term<SourceIdentifier>,
    exported: k::Term<Binding>,
    current: k::Term<ImportCheck>,
) -> k::Term<ImportCheck>;

k::equations! {
    for LinkImportName;
    link_import_name_prior_rejection: (_, _, Linked::Rejected(reason)) => Linked::Rejected(reason);
    #[k::requires(ValueNameOccupied(IdentifierText(local), scope))]
    duplicate_binding: (local, _, Linked::Ready(scope, _, _)) => Linked::Rejected(LinkIssue::ImportBindingAlreadyDefined(IdentifierText(local)));
    #[k::requires(!ValueNameOccupied(IdentifierText(local), scope))]
    callable_binding: (local, binding @ BoundName::Bound(BindingPlace::Function(callee, parameters), Expected::Fixed(result), false),
        Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, IdentifierText(local), binding),
            list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), IdentifierText(local), callee, parameters, result, []))), nominal);
    #[k::requires(!ValueNameOccupied(IdentifierText(local), scope))]
    callable_binding_named_record: (local,
        binding @ BoundName::Bound(BindingPlace::Function(callee, parameters), Expected::NamedRecord(_, fields), false),
        Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, IdentifierText(local), binding),
            list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), IdentifierText(local),
                callee, parameters, AggregateType::Record(RecordFieldLayout(fields)), []))), nominal);
    #[k::requires(!ValueNameOccupied(IdentifierText(local), scope))]
    callable_binding_declared_enum: (local,
        binding @ BoundName::Bound(BindingPlace::Function(callee, parameters), Expected::DeclaredEnum(_, layout, _), false),
        Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, IdentifierText(local), binding),
            list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), IdentifierText(local),
                callee, parameters, layout, []))), nominal);
    #[k::requires(!ValueNameOccupied(IdentifierText(local), scope))]
    callable_binding_prelude: (local,
        binding @ BoundName::Bound(BindingPlace::Function(callee, parameters), result @ Expected::PreludeEnum(_, _), false),
        Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, IdentifierText(local), binding),
            list::concat(imports, list::item(Import::Binding(Origin::Unlocated(), IdentifierText(local), callee,
                parameters, PreludeImportLayout(result), []))), nominal);
    #[k::requires(!ValueNameOccupied(IdentifierText(local), scope))]
    event_binding: (local, binding @ BoundName::Bound(BindingPlace::Event(_, _), _, _), Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, Qualified::Event(IdentifierText(local)), binding), imports, nominal);
    #[k::requires(!ValueNameOccupied(IdentifierText(local), scope))]
    effect_binding: (local, binding @ BoundName::Bound(BindingPlace::Effect(_, _), _, _), Linked::Ready(scope, imports, nominal)) =>
        Linked::Ready(map::update(scope, IdentifierText(local), binding), imports, nominal);
    #[k::equation(owise)]
    unknown_export: (_, _, _) => Linked::Rejected(LinkIssue::Other("unknown-imported-declaration"));
}
