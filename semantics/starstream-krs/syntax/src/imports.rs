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
    #[k::syntax("contract;")]
    Contract(),
    #[k::syntax("import {{ {items} }} from {path};")]
    ImportNames { items: PathImportItems, path: string::String },
    #[k::syntax("import {namespace} from {path};")]
    ImportNamespace { namespace: SourceIdentifier, path: string::String },
    #[k::syntax("import {{ }} from {path};")]
    ImportDependency { path: string::String },
}

#[k::constructors(sort = PathImportItem, result = k::KResult)]
pub enum ImportItem {
    #[k::syntax("{name}")]
    Named { name: SourceIdentifier },
    #[k::syntax("{name} as {local}")]
    Aliased { name: SourceIdentifier, local: SourceIdentifier },
}

#[k::constructors(sort = PathImportItems, result = k::KResult)]
#[k::precedence(right(More))]
pub enum ImportItems {
    #[k::syntax("{item}, {rest}")]
    More { item: PathImportItem, rest: PathImportItems },
    #[k::syntax("{item},")]
    WithTrailingComma { item: PathImportItem },
}
