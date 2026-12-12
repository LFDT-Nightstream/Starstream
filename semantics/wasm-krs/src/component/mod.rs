//! WebAssembly Component Model concrete WAT syntax, modularized into:
//!
//! - [`types`]: primitive/compound component value types, component `func` /
//!   `instance` / `component` types, and `core type` (`func` / `module` types).
//! - [`resources`]: resource types (`(sub resource)`, `(eq ...)`), `(own ...)`,
//!   `(borrow ...)`, and resource canonicals (`canon resource.{new,drop,rep}`).
//! - [`canonicals`]: `canon lift`, `canon lower`, and canonical options.
//! - [`structure`]: `(component ...)`, `(core module ...)`, instantiation,
//!   aliases, imports/exports (`CompExternName` is an open sort extensible by
//!   downstream crates such as `starstream-wasm-extensions-krs`), and `(start ...)`.
//!
//! Like Core Wasm, all space-separated sequences use right-recursive non-empty
//! constructors so `krs-unparse` round-trips every component cleanly with zero
//! `Warning::EmptyList` fallbacks.

pub mod canonicals;
pub mod resources;
pub mod structure;
pub mod types;

use crate::core::{
    AnnotationPayload, AnnotationPayloadSort, CustomAnnotation, ExportDesc, FuncType,
};
use crate::lexical::{Index, WasmString};
use crate::{ScriptCmd, ScriptCmdSort};

k::sorts! {
    // Non-empty sequence of component value types.
    CompValTypes;
    // Top-level component type definition (`CompDefinedType`, `CompFuncType`, `(instance ...)`, `(component ...)`, `(resource ...)`).
    CompTypeDef;
    // Component value type (an inline `CompDefinedType` or a type `Index`).
    CompValType: CompValTypes;
    // Component defined type (primitives, `record`, `variant`, `list`, `tuple`, `flags`, `enum`, `option`, `result`, `own`, `borrow`).
    CompDefinedType: CompTypeDef + CompValType;
    // Component primitive value type (`bool`, `s8`..`u64`, `f32`, `f64`, `char`, `string`).
    PrimValType: CompDefinedType;
    // Non-empty sequence of `(field ...)` declarations in a `record`.
    RecordFields;
    // Single `(field "name" <valtype>)` inside a `record`.
    RecordField: RecordFields;
    // Non-empty sequence of `(case ...)` declarations in a `variant`.
    VariantCases;
    // Single `(case "name" <valtype>?)` inside a `variant`.
    VariantCase: VariantCases;

    // Non-empty component function signature (`CompParams`, `CompResults`, or `CompParams CompResults`).
    CompFuncSig;
    // Non-empty sequence of component function parameters.
    CompParams: CompFuncSig;
    // Component function parameter `(param "name" <valtype>)`.
    CompParam: CompParams;
    // Non-empty sequence of component function results.
    CompResults: CompFuncSig;
    // Component function result `(result <valtype>)` or named `(result "name" <valtype>)`.
    CompResult: CompResults;
    // Component function type `(func ...)`.
    CompFuncType: CompTypeDef;

    // Type bound in a component import/export: `(eq idx)` or `(sub resource)`.
    TypeBound;
    // Extern type description (`(core module ...)`, `(func ...)`, `(value ...)`, `(type ...)`, `(instance ...)`, `(component ...)`).
    CompExternDesc;
    // Component extern name (`"name"`; open sort so extension crates can attach qualifiers).
    CompExternName;

    // Non-empty sequence of core module type declarations.
    CoreModuleTypeDecls;
    // Declaration inside a `(core type (module ...))` module type.
    CoreModuleTypeDecl: CoreModuleTypeDecls;
    // Core type inside a component (`FuncType` or `(module ...)`).
    CoreTypeDef;

    // Non-empty sequence of instance type declarations.
    InstanceTypeDecls;
    // Declaration inside a component `(instance ...)` type.
    InstanceTypeDecl: InstanceTypeDecls;
    // Non-empty sequence of component type declarations.
    ComponentTypeDecls;
    // Declaration inside a component `(component ...)` type.
    ComponentTypeDecl: ComponentTypeDecls;

    // Non-empty sequence of canonical ABI options.
    CanonOpts;
    // Canonical ABI option (`string-encoding=utf8`, `(memory idx)`, `(realloc idx)`, `(post-return idx)`).
    CanonOpt: CanonOpts;
    // Core function reference in `canon lift`: `(core func idx)` or `(core func $inst "name")`.
    CoreFuncRef;
    // Component function reference in `canon lower`: `(func idx)` or `(func $inst "name")`.
    CompFuncRef;
    // `(canon lift <core-func-ref> <opt>*)` clause.
    CanonLiftExpr;
    // `(canon lower <comp-func-ref> <opt>*)` clause.
    CanonLowerExpr;

    // Non-empty sequence of inline component export abbreviations: `(export "name")+`.
    CompInlineExports;
    // Single inline component export abbreviation: `(export "name")`.
    CompInlineExport: CompInlineExports;

    // Target of a core alias (`(core func ...)`, `(core table ...)`, `(core memory ...)`, `(core global ...)`).
    CoreAliasTarget;
    // Target of a component export alias (`(func ...)`, `(value ...)`, `(type ...)`, `(instance ...)`, `(component ...)`, `(core module ...)`).
    CompAliasTarget;
    // Target of an outer alias (`(type ...)`, `(core type ...)`, `(core module ...)`, `(component ...)`).
    OuterAliasTarget;
    // Non-empty sequence of component fields.
    ComponentFields;
    // Field inside a `(component ...)`.
    ComponentField: ComponentFields;
    // Component alias form (`(alias export ...)`, `(alias core export ...)`, `(alias outer ...)`).
    CompAlias: ComponentField + InstanceTypeDecl + ComponentTypeDecl;

    // Non-empty sequence of core instantiation arguments.
    CoreInstantiateArgs;
    // Core instantiation argument (`(with "name" (instance idx))`).
    CoreInstantiateArg: CoreInstantiateArgs;
    // `(instantiate <module> <arg>*)` clause.
    CoreInstantiateExpr;
    // Non-empty sequence of inline core instance exports.
    CoreInstanceExports;
    // Inline core instance export (`(export "name" <core-instance-export-desc>)`).
    CoreInstanceExport: CoreInstanceExports;
    // Descriptor in an inline core instance export (core `ExportDesc` or inline alias `(func|table|memory|global $inst "name")`).
    CoreInstanceExportDesc;
    // Non-empty sequence of component instantiation arguments.
    CompInstantiateArgs;
    // Component instantiation argument (`(with "name" <comp-item-ref>)`).
    CompInstantiateArg: CompInstantiateArgs;
    // `(instantiate <component> <arg>*)` clause.
    CompInstantiateExpr;
    // Reference to a component item (`(func idx)`, `(instance idx)`, `(component idx)`, `(type idx)`, `(value idx)`, `(core module idx)`).
    CompItemRef;
    // Non-empty sequence of inline component instance exports.
    CompInstanceExports;
    // Inline component instance export (`(export <name> <item-ref>)`).
    CompInstanceExport: CompInstanceExports;
    // Non-empty `(start ...)` argument/result tail.
    CompStartTail;
    // Non-empty sequence of component start arguments.
    CompStartArgs: CompStartTail;
    // Value argument in `(start ...)`.
    CompStartArg: CompStartArgs;
    // Non-empty sequence of component start results.
    CompStartResults: CompStartTail;
    // Result binder in `(start ...)`.
    CompStartResult: CompStartResults;

    // Top-level WebAssembly Component (also allowed inside `(@custom "component-type" ...)`).
    Component: ScriptCmd + AnnotationPayload;

    impl CompValType for Index;
    impl CompExternName for WasmString;
    impl CoreTypeDef for FuncType;
    impl CoreInstanceExportDesc for ExportDesc;
    impl ComponentField for CustomAnnotation;
}

/// Non-empty sequence of component value types (`CompValType+`).
#[k::constructors(sort = CompValTypes, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompValTypesSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompValType, tail: CompValTypes },
}

/// Non-empty sequence of `(field ...)` declarations in a `record` (`RecordField+`).
#[k::constructors(sort = RecordFields, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum RecordFieldsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: RecordField, tail: RecordFields },
}

/// Non-empty sequence of `(case ...)` declarations in a `variant` (`VariantCase+`).
#[k::constructors(sort = VariantCases, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum VariantCasesSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: VariantCase, tail: VariantCases },
}

/// Non-empty sequence of component function parameters (`CompParam+`).
#[k::constructors(sort = CompParams, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompParamsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompParam, tail: CompParams },
}

/// Non-empty sequence of component function results (`CompResult+`).
#[k::constructors(sort = CompResults, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompResultsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompResult, tail: CompResults },
}

/// Combined component params + results when both are present.
#[k::constructors(sort = CompFuncSig, result = k::KResult)]
#[rustfmt::skip]
pub enum CompFuncSigSyntax {
    #[k::syntax("{params} {results}")]
    Both { params: CompParams, results: CompResults },
}

/// Non-empty sequence of core module type declarations (`CoreModuleTypeDecl+`).
#[k::constructors(sort = CoreModuleTypeDecls, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CoreModuleTypeDeclsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CoreModuleTypeDecl, tail: CoreModuleTypeDecls },
}

/// Non-empty sequence of instance type declarations (`InstanceTypeDecl+`).
#[k::constructors(sort = InstanceTypeDecls, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum InstanceTypeDeclsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: InstanceTypeDecl, tail: InstanceTypeDecls },
}

/// Non-empty sequence of component type declarations (`ComponentTypeDecl+`).
#[k::constructors(sort = ComponentTypeDecls, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ComponentTypeDeclsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ComponentTypeDecl, tail: ComponentTypeDecls },
}

/// Non-empty sequence of canonical ABI options (`CanonOpt+`).
#[k::constructors(sort = CanonOpts, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CanonOptsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CanonOpt, tail: CanonOpts },
}

/// Non-empty sequence of core instantiation arguments (`CoreInstantiateArg+`).
#[k::constructors(sort = CoreInstantiateArgs, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CoreInstantiateArgsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CoreInstantiateArg, tail: CoreInstantiateArgs },
}

/// Non-empty sequence of inline core instance exports (`CoreInstanceExport+`).
#[k::constructors(sort = CoreInstanceExports, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CoreInstanceExportsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CoreInstanceExport, tail: CoreInstanceExports },
}

/// Non-empty sequence of component instantiation arguments (`CompInstantiateArg+`).
#[k::constructors(sort = CompInstantiateArgs, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompInstantiateArgsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompInstantiateArg, tail: CompInstantiateArgs },
}

/// Non-empty sequence of inline component instance exports (`CompInstanceExport+`).
#[k::constructors(sort = CompInstanceExports, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompInstanceExportsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompInstanceExport, tail: CompInstanceExports },
}

/// Non-empty sequence of component start arguments (`CompStartArg+`).
#[k::constructors(sort = CompStartArgs, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompStartArgsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompStartArg, tail: CompStartArgs },
}

/// Non-empty sequence of component start results (`CompStartResult+`).
#[k::constructors(sort = CompStartResults, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompStartResultsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompStartResult, tail: CompStartResults },
}

/// Combined component start args + results when both are present.
#[k::constructors(sort = CompStartTail, result = k::KResult)]
#[rustfmt::skip]
pub enum CompStartTailSyntax {
    #[k::syntax("{args} {results}")]
    Both {
        args: CompStartArgs,
        results: CompStartResults,
    },
}

/// Non-empty sequence of inline component export abbreviations (`CompInlineExport+`).
#[k::constructors(sort = CompInlineExports, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompInlineExportsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompInlineExport, tail: CompInlineExports },
}

/// Non-empty sequence of component fields (`ComponentField+`).
#[k::constructors(sort = ComponentFields, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ComponentFieldsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ComponentField, tail: ComponentFields },
}
