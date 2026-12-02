//! Source-level declarations that describe the surrounding module.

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
    #[k::syntax("import {{ {items} }} from {path};")]
    ImportNames {
        items: PathImportItems,
        path: string::String,
    },
    #[k::syntax("import {namespace} from {path};")]
    ImportNamespace {
        namespace: SourceIdentifier,
        path: string::String,
    },
    #[k::syntax("import {{ }} from {path};")]
    ImportDependency { path: string::String },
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
