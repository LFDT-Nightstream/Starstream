//! WebAssembly Component Model concrete WAT syntax, modularized into:
//!
//! - [`types`]: primitive/compound component value types, component `func` /
//!   `instance` / `component` types, and `core type` (`func` / `module` types).
//! - [`resources`]: resource types (`(sub resource)`, `(eq ...)`), `(own ...)`,
//!   `(borrow ...)`, and resource canonicals (`canon resource.{new,drop,rep}`).
//! - [`canonicals`]: `canon lift`, `canon lower`, and canonical options.
//! - [`structure`]: `(component ...)`, `(core module ...)`, instantiation,
//!   aliases, imports/exports (with Starstream's `(external-id ...)` and
//!   `(implements ...)` extern names), and `(start ...)`.

pub mod canonicals;
pub mod resources;
pub mod structure;
pub mod types;

use crate::core::{AnnotationPayload, AnnotationPayloadSort, CustomAnnotation, FuncType};
use crate::lexical::Index;
use crate::{WasmDocument, WasmDocumentSort};

k::sorts! {
    // Top-level component type definition (`CompDefinedType`, `CompFuncType`, `(instance ...)`, `(component ...)`, `(resource ...)`).
    CompTypeDef;
    // Component value type (an inline `CompDefinedType` or a type `Index`).
    CompValType;
    // Component defined type (primitives, `record`, `variant`, `list`, `tuple`, `flags`, `enum`, `option`, `result`, `own`, `borrow`).
    CompDefinedType: CompTypeDef + CompValType;
    // Component primitive value type (`bool`, `s8`..`u64`, `f32`, `f64`, `char`, `string`).
    PrimValType: CompDefinedType;
    // Single `(field "name" <valtype>)` inside a `record`.
    RecordField;
    // Single `(case "name" <valtype>?)` inside a `variant`.
    VariantCase;

    // Component function parameter `(param "name" <valtype>)`.
    CompParam;
    // Component function result `(result <valtype>)` or `(result "name" <valtype>)`.
    CompResult;
    // Component function type `(func ...)`.
    CompFuncType: CompTypeDef;

    // Type bound in a component import/export: `(eq idx)` or `(sub resource)`.
    TypeBound;
    // Extern type description (`(core module ...)`, `(func ...)`, `(value ...)`, `(type ...)`, `(instance ...)`, `(component ...)`).
    CompExternDesc;
    // Component extern name (`"name"`, optionally qualified with `(implements "...")`, `(version-suffix "...")`, `(external-id "...")`).
    CompExternName;
    // Single qualifier on a `CompExternName`.
    CompExternNameAttr;

    // Declaration inside a `(core type (module ...))` module type.
    CoreModuleTypeDecl;
    // Core type inside a component (`FuncType` or `(module ...)`).
    CoreTypeDef;

    // Declaration inside a component `(instance ...)` type.
    InstanceTypeDecl;
    // Declaration inside a component `(component ...)` type.
    ComponentTypeDecl;

    // Canonical ABI option (`string-encoding=utf8`, `(memory idx)`, `(realloc idx)`, `(post-return idx)`).
    CanonOpt;

    // Target of a core alias (`(core func ...)`, `(core table ...)`, `(core memory ...)`, `(core global ...)`).
    CoreAliasTarget;
    // Target of a component export alias (`(func ...)`, `(value ...)`, `(type ...)`, `(instance ...)`, `(component ...)`, `(core module ...)`).
    CompAliasTarget;
    // Target of an outer alias (`(type ...)`, `(core type ...)`, `(core module ...)`, `(component ...)`).
    OuterAliasTarget;
    // Field inside a `(component ...)`.
    ComponentField;
    // Component alias form (`(alias export ...)`, `(alias core export ...)`, `(alias outer ...)`).
    CompAlias: ComponentField + InstanceTypeDecl + ComponentTypeDecl;

    // Core instantiation argument (`(with "name" (instance idx))`).
    CoreInstantiateArg;
    // Inline core instance export (`(export "name" <core-export-desc>)`).
    CoreInstanceExport;
    // Component instantiation argument (`(with "name" <comp-item-ref>)`).
    CompInstantiateArg;
    // Reference to a component item (`(func idx)`, `(instance idx)`, `(component idx)`, `(type idx)`, `(value idx)`, `(core module idx)`).
    CompItemRef;
    // Inline component instance export (`(export <name> <item-ref>)`).
    CompInstanceExport;
    // Value argument or result binder in `(start ...)`.
    CompStartArg;
    CompStartResult;

    // Top-level WebAssembly Component (also allowed inside `(@custom "component-type" ...)`).
    Component: WasmDocument + AnnotationPayload;

    impl CompValType for Index;
    impl CoreTypeDef for FuncType;
    impl ComponentField for CustomAnnotation;
}

/// Space-separated list of component value types.
#[k::syntax_list(separator = "")]
pub enum CompValTypes {
    Cons {
        head: CompValType,
        tail: CompValTypes,
    },
    Nil(),
}

/// Space-separated list of `(field ...)` declarations in a `record`.
#[k::syntax_list(separator = "")]
pub enum RecordFields {
    Cons {
        head: RecordField,
        tail: RecordFields,
    },
    Nil(),
}

/// Space-separated list of `(case ...)` declarations in a `variant`.
#[k::syntax_list(separator = "")]
pub enum VariantCases {
    Cons {
        head: VariantCase,
        tail: VariantCases,
    },
    Nil(),
}

/// Space-separated list of component function parameters.
#[k::syntax_list(separator = "")]
pub enum CompParams {
    Cons { head: CompParam, tail: CompParams },
    Nil(),
}

/// Space-separated list of component function results.
#[k::syntax_list(separator = "")]
pub enum CompResults {
    Cons { head: CompResult, tail: CompResults },
    Nil(),
}

/// Space-separated list of qualifiers on a `CompExternName`.
#[k::syntax_list(separator = "")]
pub enum CompExternNameAttrs {
    Cons {
        head: CompExternNameAttr,
        tail: CompExternNameAttrs,
    },
    Nil(),
}

/// Space-separated list of core module type declarations.
#[k::syntax_list(separator = "")]
pub enum CoreModuleTypeDecls {
    Cons {
        head: CoreModuleTypeDecl,
        tail: CoreModuleTypeDecls,
    },
    Nil(),
}

/// Space-separated list of instance type declarations.
#[k::syntax_list(separator = "")]
pub enum InstanceTypeDecls {
    Cons {
        head: InstanceTypeDecl,
        tail: InstanceTypeDecls,
    },
    Nil(),
}

/// Space-separated list of component type declarations.
#[k::syntax_list(separator = "")]
pub enum ComponentTypeDecls {
    Cons {
        head: ComponentTypeDecl,
        tail: ComponentTypeDecls,
    },
    Nil(),
}

/// Space-separated list of canonical ABI options.
#[k::syntax_list(separator = "")]
pub enum CanonOpts {
    Cons { head: CanonOpt, tail: CanonOpts },
    Nil(),
}

/// Space-separated list of core instantiation arguments.
#[k::syntax_list(separator = "")]
pub enum CoreInstantiateArgs {
    Cons {
        head: CoreInstantiateArg,
        tail: CoreInstantiateArgs,
    },
    Nil(),
}

/// Space-separated list of inline core instance exports.
#[k::syntax_list(separator = "")]
pub enum CoreInstanceExports {
    Cons {
        head: CoreInstanceExport,
        tail: CoreInstanceExports,
    },
    Nil(),
}

/// Space-separated list of component instantiation arguments.
#[k::syntax_list(separator = "")]
pub enum CompInstantiateArgs {
    Cons {
        head: CompInstantiateArg,
        tail: CompInstantiateArgs,
    },
    Nil(),
}

/// Space-separated list of inline component instance exports.
#[k::syntax_list(separator = "")]
pub enum CompInstanceExports {
    Cons {
        head: CompInstanceExport,
        tail: CompInstanceExports,
    },
    Nil(),
}

/// Space-separated list of component start arguments.
#[k::syntax_list(separator = "")]
pub enum CompStartArgs {
    Cons {
        head: CompStartArg,
        tail: CompStartArgs,
    },
    Nil(),
}

/// Space-separated list of component start results.
#[k::syntax_list(separator = "")]
pub enum CompStartResults {
    Cons {
        head: CompStartResult,
        tail: CompStartResults,
    },
    Nil(),
}

/// Space-separated list of component fields.
#[k::syntax_list(separator = "")]
pub enum ComponentFields {
    Cons {
        head: ComponentField,
        tail: ComponentFields,
    },
    Nil(),
}
