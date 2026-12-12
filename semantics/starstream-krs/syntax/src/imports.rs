//! Source-level declarations that describe the surrounding module.

#[cfg(not(syntax_mode = "ast_only"))]
use crate::quoted::{DecodeQuotedSource, QuotedSource};
use crate::{SourceDeclaration, SourceIdentifier};
use k::builtin::string;

k::sorts! {
    PathImportItems;
    PathImportItem: PathImportItems;
}

#[k::constructors(sort = SourceDeclaration, result = k::KResult)]
pub enum ModuleDeclaration {
    #[k::syntax("import {{ {items} }} from {namespace}:{package}/{interface};")]
    ImportWit {
        items: PathImportItems,
        namespace: SourceIdentifier,
        package: SourceIdentifier,
        interface: SourceIdentifier,
    },
    #[k::syntax("import {{ {items} }} from {namespace}:{package};")]
    ImportWitPackageNames {
        items: PathImportItems,
        namespace: SourceIdentifier,
        package: SourceIdentifier,
    },
    #[k::syntax("import {alias} from {namespace}:{package};")]
    ImportWitPackageNamespace {
        alias: SourceIdentifier,
        namespace: SourceIdentifier,
        package: SourceIdentifier,
    },
    #[k::syntax("import {alias} from {namespace}:{package}/{interface};")]
    ImportWitInterfaceNamespace {
        alias: SourceIdentifier,
        namespace: SourceIdentifier,
        package: SourceIdentifier,
        interface: SourceIdentifier,
    },
    #[k::syntax("import {{}} from {namespace}:{package};")]
    ImportWitPackageDependency {
        namespace: SourceIdentifier,
        package: SourceIdentifier,
    },
    #[k::syntax("import {{}} from {namespace}:{package}/{interface};")]
    ImportWitInterfaceDependency {
        namespace: SourceIdentifier,
        package: SourceIdentifier,
        interface: SourceIdentifier,
    },
    #[k::syntax("contract;")]
    Contract(),
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("import {{ {items} }} from {path};")]
    #[k::desugar]
    ParsedImportNames {
        items: PathImportItems,
        path: QuotedSource,
    },
    #[k::syntax("#importNames({items}, {path})", internal)]
    ImportNames {
        items: PathImportItems,
        path: string::String,
    },
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("import {namespace} from {path};")]
    #[k::desugar]
    ParsedImportNamespace {
        namespace: SourceIdentifier,
        path: QuotedSource,
    },
    #[k::syntax("#importNamespace({namespace}, {path})", internal)]
    ImportNamespace {
        namespace: SourceIdentifier,
        path: string::String,
    },
    #[cfg(not(syntax_mode = "ast_only"))]
    #[k::syntax("import {{ }} from {path};")]
    #[k::desugar]
    ParsedImportDependency { path: QuotedSource },
    #[k::syntax("#importDependency({path})", internal)]
    ImportDependency { path: string::String },
}

#[cfg(not(syntax_mode = "ast_only"))]
#[k::desugar]
fn import_names(
    k::term![ModuleDeclaration::ParsedImportNames(items, path)]: k::Term<SourceDeclaration>,
) -> k::Term<SourceDeclaration> {
    ModuleDeclaration::ImportNames(items, DecodeQuotedSource(path))
}

#[cfg(not(syntax_mode = "ast_only"))]
#[k::desugar]
fn import_namespace(
    k::term![ModuleDeclaration::ParsedImportNamespace(namespace, path)]: k::Term<SourceDeclaration>,
) -> k::Term<SourceDeclaration> {
    ModuleDeclaration::ImportNamespace(namespace, DecodeQuotedSource(path))
}

#[cfg(not(syntax_mode = "ast_only"))]
#[k::desugar]
fn import_dependency(
    k::term![ModuleDeclaration::ParsedImportDependency(path)]: k::Term<SourceDeclaration>,
) -> k::Term<SourceDeclaration> {
    ModuleDeclaration::ImportDependency(DecodeQuotedSource(path))
}

#[k::constructors(sort = PathImportItem, result = k::KResult)]
pub enum ImportItem {
    #[k::syntax("{name}")]
    Named { name: SourceIdentifier },
    #[k::syntax("{name} as {local}")]
    Aliased {
        name: SourceIdentifier,
        local: SourceIdentifier,
    },
}

#[k::constructors(sort = PathImportItems, result = k::KResult)]
#[k::precedence((WithTrailingComma) > right(More))]
pub enum ImportItems {
    #[k::syntax("{item}, {rest}")]
    More {
        item: PathImportItem,
        rest: PathImportItems,
    },
    #[k::syntax("{item},")]
    WithTrailingComma { item: PathImportItem },
}
