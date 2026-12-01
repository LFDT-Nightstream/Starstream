//! WebAssembly Component Model top-level structure, aliases, instantiation,
//! imports, exports, and Starstream extern-name extensions.
//!
//! Includes `(external-id "...")`, `(implements "...")`, and
//! `(version-suffix "...")` on `CompExternName` (matching `wasmprinter` and
//! Starstream's `wasm_component_model_implements(true)` runtime config), and
//! registers `Component` as an `AnnotationPayload` so Starstream's
//! `(@custom "component-type" (component ...))` parses seamlessly.

use crate::component::{
    CompAlias, CompAliasTarget, CompExternDesc, CompExternName, CompExternNameAttr,
    CompExternNameAttrs, CompInstanceExport, CompInstanceExports, CompInstantiateArg,
    CompInstantiateArgs, CompInstantiateExpr, CompItemRef, CompStartArg, CompStartResult,
    CompStartTail, CompTypeDef, Component, ComponentField, ComponentFields, CoreAliasTarget,
    CoreInstanceExport, CoreInstanceExports, CoreInstantiateArg, CoreInstantiateArgs,
    CoreInstantiateExpr, CoreTypeDef, OuterAliasTarget,
};
use crate::core::{ExportDesc, ModuleFields};
use crate::lexical::{Index, WasmId, WasmString, WasmStrings};

/// Optional qualifiers attached to a Component Model extern name.
#[k::constructors(sort = CompExternNameAttr, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameAttrSyntax {
    /// Component Model `implements` proposal (`(implements "...")`).
    #[k::syntax("(implements {name})")]
    Implements { name: WasmString },
    /// Component Model `version-suffix` qualifier (`(version-suffix "...")`).
    #[k::syntax("(version-suffix {suffix})")]
    VersionSuffix { suffix: WasmString },
    /// Starstream / Component Model `external-id` qualifier (`(external-id "...")`).
    #[k::syntax("(external-id {id})")]
    ExternalId { id: WasmString },
}

/// Component extern name with one or more qualifiers (bare `"name"` is a
/// `CompExternName` via `impl CompExternName for WasmString`).
#[k::constructors(sort = CompExternName, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameSyntax {
    #[k::syntax("{name} {attrs}")]
    ExternName {
        name: WasmString,
        attrs: CompExternNameAttrs,
    },
}

/// Target descriptor of `(alias core export ...)`.
#[k::constructors(sort = CoreAliasTarget, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreAliasTargetSyntax {
    #[k::syntax("(core func)")] Func(),
    #[k::syntax("(core func {id})")] FuncNamed { id: WasmId },
    #[k::syntax("(core table)")] Table(),
    #[k::syntax("(core table {id})")] TableNamed { id: WasmId },
    #[k::syntax("(core memory)")] Memory(),
    #[k::syntax("(core memory {id})")] MemoryNamed { id: WasmId },
    #[k::syntax("(core global)")] Global(),
    #[k::syntax("(core global {id})")] GlobalNamed { id: WasmId },
}

/// Target descriptor of `(alias export ...)`.
#[k::constructors(sort = CompAliasTarget, result = k::KResult)]
#[rustfmt::skip]
pub enum CompAliasTargetSyntax {
    #[k::syntax("(core module)")] CoreModule(),
    #[k::syntax("(core module {id})")] CoreModuleNamed { id: WasmId },
    #[k::syntax("(func)")] Func(),
    #[k::syntax("(func {id})")] FuncNamed { id: WasmId },
    #[k::syntax("(value)")] Value(),
    #[k::syntax("(value {id})")] ValueNamed { id: WasmId },
    #[k::syntax("(type)")] Type(),
    #[k::syntax("(type {id})")] TypeNamed { id: WasmId },
    #[k::syntax("(instance)")] Instance(),
    #[k::syntax("(instance {id})")] InstanceNamed { id: WasmId },
    #[k::syntax("(component)")] Component(),
    #[k::syntax("(component {id})")] ComponentNamed { id: WasmId },
}

/// Target descriptor of `(alias outer ...)`.
#[k::constructors(sort = OuterAliasTarget, result = k::KResult)]
#[rustfmt::skip]
pub enum OuterAliasTargetSyntax {
    #[k::syntax("(core module)")] CoreModule(),
    #[k::syntax("(core module {id})")] CoreModuleNamed { id: WasmId },
    #[k::syntax("(core type)")] CoreType(),
    #[k::syntax("(core type {id})")] CoreTypeNamed { id: WasmId },
    #[k::syntax("(type)")] Type(),
    #[k::syntax("(type {id})")] TypeNamed { id: WasmId },
    #[k::syntax("(component)")] Component(),
    #[k::syntax("(component {id})")] ComponentNamed { id: WasmId },
}

/// Component Model alias declarations.
#[k::constructors(sort = CompAlias, result = k::KResult)]
#[rustfmt::skip]
pub enum CompAliasSyntax {
    #[k::syntax("(alias export {instance} {name} {target})")]
    Export {
        instance: Index,
        name: WasmString,
        target: CompAliasTarget,
    },
    #[k::syntax("(alias core export {instance} {name} {target})")]
    CoreExport {
        instance: Index,
        name: WasmString,
        target: CoreAliasTarget,
    },
    #[k::syntax("(alias outer {count} {idx} {target})")]
    Outer {
        count: Index,
        idx: Index,
        target: OuterAliasTarget,
    },
}

/// Core instantiation argument: `(with "name" (instance <idx>))`.
#[k::constructors(sort = CoreInstantiateArg, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreInstantiateArgSyntax {
    #[k::syntax("(with {name} (instance {instance}))")]
    WithInstance { name: WasmString, instance: Index },
}

/// Inline export inside `(core instance (export "name" <desc>) ...)`.
#[k::constructors(sort = CoreInstanceExport, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreInstanceExportSyntax {
    #[k::syntax("(export {name} {desc})")]
    Export { name: WasmString, desc: ExportDesc },
}

/// Reference to a component-level item (used in exports and instantiation arguments).
#[k::constructors(sort = CompItemRef, result = k::KResult)]
#[rustfmt::skip]
pub enum CompItemRefSyntax {
    #[k::syntax("(core module {idx})")] CoreModule { idx: Index },
    #[k::syntax("(func {idx})")] Func { idx: Index },
    #[k::syntax("(value {idx})")] Value { idx: Index },
    #[k::syntax("(type {idx})")] Type { idx: Index },
    #[k::syntax("(instance {idx})")] Instance { idx: Index },
    #[k::syntax("(component {idx})")] Component { idx: Index },
}

/// Component instantiation argument: `(with "name" <item-ref>)`.
#[k::constructors(sort = CompInstantiateArg, result = k::KResult)]
#[rustfmt::skip]
pub enum CompInstantiateArgSyntax {
    #[k::syntax("(with {name} {item})")]
    With { name: WasmString, item: CompItemRef },
}

/// Inline export inside `(instance (export <name> <item-ref>) ...)`.
#[k::constructors(sort = CompInstanceExport, result = k::KResult)]
#[rustfmt::skip]
pub enum CompInstanceExportSyntax {
    #[k::syntax("(export {name} {item})")]
    Export {
        name: CompExternName,
        item: CompItemRef,
    },
}

/// Start-function value argument: `(value <idx>)`.
#[k::constructors(sort = CompStartArg, result = k::KResult)]
#[rustfmt::skip]
pub enum CompStartArgSyntax {
    #[k::syntax("(value {idx})")]
    Value { idx: Index },
}

/// Start-function result binder: `(result (value))` or `(result (value $id))`.
#[k::constructors(sort = CompStartResult, result = k::KResult)]
#[rustfmt::skip]
pub enum CompStartResultSyntax {
    #[k::syntax("(result (value))")]
    Result(),
    #[k::syntax("(result (value {id}))")]
    ResultNamed { id: WasmId },
}

/// `(instantiate <module> <arg>*)` clause for core module instantiation.
#[k::constructors(sort = CoreInstantiateExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreInstantiateExprSyntax {
    #[k::syntax("(instantiate {module})")]
    Empty { module: Index },
    #[k::syntax("(instantiate {module} {args})")]
    WithArgs {
        module: Index,
        args: CoreInstantiateArgs,
    },
}

/// `(instantiate <component> <arg>*)` clause for component instantiation.
#[k::constructors(sort = CompInstantiateExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum CompInstantiateExprSyntax {
    #[k::syntax("(instantiate {component})")]
    Empty { component: Index },
    #[k::syntax("(instantiate {component} {args})")]
    WithArgs {
        component: Index,
        args: CompInstantiateArgs,
    },
}

/// Component Model fields inside `(component ...)`.
#[k::constructors(sort = ComponentField, result = k::KResult)]
#[rustfmt::skip]
pub enum ComponentFieldSyntax {
    // -- Embedded Core Modules --
    #[k::syntax("(core module)")]
    CoreModuleEmpty(),
    #[k::syntax("(core module {id})")]
    CoreModuleNamedEmpty { id: WasmId },
    #[k::syntax("(core module {fields})")]
    CoreModule { fields: ModuleFields },
    #[k::syntax("(core module {id} {fields})")]
    CoreModuleNamed { id: WasmId, fields: ModuleFields },
    #[k::syntax("(core module binary {bytes})")]
    CoreModuleBinary { bytes: WasmStrings },
    #[k::syntax("(core module {id} binary {bytes})")]
    CoreModuleBinaryNamed { id: WasmId, bytes: WasmStrings },
    #[k::syntax("(core module quote {strings})")]
    CoreModuleQuote { strings: WasmStrings },
    #[k::syntax("(core module {id} quote {strings})")]
    CoreModuleQuoteNamed { id: WasmId, strings: WasmStrings },

    // -- Core Types --
    #[k::syntax("(core type {ty})")]
    CoreType { ty: CoreTypeDef },
    #[k::syntax("(core type {id} {ty})")]
    CoreTypeNamed { id: WasmId, ty: CoreTypeDef },

    // -- Core Instances --
    #[k::syntax("(core instance {inst})")]
    CoreInstanceInstantiate { inst: CoreInstantiateExpr },
    #[k::syntax("(core instance {id} {inst})")]
    CoreInstanceInstantiateNamed {
        id: WasmId,
        inst: CoreInstantiateExpr,
    },
    #[k::syntax("(core instance)")]
    CoreInstanceEmpty(),
    #[k::syntax("(core instance {id})")]
    CoreInstanceNamedEmpty { id: WasmId },
    #[k::syntax("(core instance {exports})")]
    CoreInstanceFromExports { exports: CoreInstanceExports },
    #[k::syntax("(core instance {id} {exports})")]
    CoreInstanceFromExportsNamed {
        id: WasmId,
        exports: CoreInstanceExports,
    },

    // -- Nested Components --
    #[k::syntax("(component)")]
    NestedComponentEmpty(),
    #[k::syntax("(component {id})")]
    NestedComponentNamedEmpty { id: WasmId },
    #[k::syntax("(component {fields})")]
    NestedComponent { fields: ComponentFields },
    #[k::syntax("(component {id} {fields})")]
    NestedComponentNamed {
        id: WasmId,
        fields: ComponentFields,
    },
    #[k::syntax("(component binary {bytes})")]
    NestedComponentBinary { bytes: WasmStrings },
    #[k::syntax("(component {id} binary {bytes})")]
    NestedComponentBinaryNamed { id: WasmId, bytes: WasmStrings },

    // -- Component Types --
    #[k::syntax("(type {ty})")]
    Type { ty: CompTypeDef },
    #[k::syntax("(type {id} {ty})")]
    TypeNamed { id: WasmId, ty: CompTypeDef },

    // -- Component Instances --
    #[k::syntax("(instance {inst})")]
    InstanceInstantiate { inst: CompInstantiateExpr },
    #[k::syntax("(instance {id} {inst})")]
    InstanceInstantiateNamed {
        id: WasmId,
        inst: CompInstantiateExpr,
    },
    #[k::syntax("(instance)")]
    InstanceEmpty(),
    #[k::syntax("(instance {id})")]
    InstanceNamedEmpty { id: WasmId },
    #[k::syntax("(instance {exports})")]
    InstanceFromExports { exports: CompInstanceExports },
    #[k::syntax("(instance {id} {exports})")]
    InstanceFromExportsNamed {
        id: WasmId,
        exports: CompInstanceExports,
    },

    // -- Imports --
    #[k::syntax("(import {name} {desc})")]
    Import {
        name: CompExternName,
        desc: CompExternDesc,
    },

    // -- Exports (with optional type ascription) --
    #[k::syntax("(export {name} {item})")]
    Export {
        name: CompExternName,
        item: CompItemRef,
    },
    #[k::syntax("(export {id} {name} {item})")]
    ExportNamed {
        id: WasmId,
        name: CompExternName,
        item: CompItemRef,
    },
    #[k::syntax("(export {name} {item} {ascription})")]
    ExportAscribed {
        name: CompExternName,
        item: CompItemRef,
        ascription: CompExternDesc,
    },
    #[k::syntax("(export {id} {name} {item} {ascription})")]
    ExportAscribedNamed {
        id: WasmId,
        name: CompExternName,
        item: CompItemRef,
        ascription: CompExternDesc,
    },

    // -- Start --
    #[k::syntax("(start {func})")]
    StartEmpty { func: Index },
    #[k::syntax("(start {func} {tail})")]
    Start { func: Index, tail: CompStartTail },
}

/// Top-level WebAssembly Component forms.
#[k::constructors(sort = Component, result = k::KResult)]
#[rustfmt::skip]
pub enum ComponentSyntax {
    #[k::syntax("(component)")]
    Empty(),
    #[k::syntax("(component {id})")]
    EmptyNamed { id: WasmId },
    #[k::syntax("(component {fields})")]
    Text { fields: ComponentFields },
    #[k::syntax("(component {id} {fields})")]
    TextNamed {
        id: WasmId,
        fields: ComponentFields,
    },
    #[k::syntax("(component binary {bytes})")]
    Binary { bytes: WasmStrings },
    #[k::syntax("(component {id} binary {bytes})")]
    BinaryNamed { id: WasmId, bytes: WasmStrings },
    #[k::syntax("(component quote {strings})")]
    Quote { strings: WasmStrings },
    #[k::syntax("(component {id} quote {strings})")]
    QuoteNamed { id: WasmId, strings: WasmStrings },
}
