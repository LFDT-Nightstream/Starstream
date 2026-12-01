//! WebAssembly Component Model type syntax (primitives, compound types,
//! component `func`/`instance`/`component` types, and `core type`).

use crate::component::{
    CompDefinedType, CompExternDesc, CompExternName, CompFuncSig, CompFuncType, CompParam,
    CompResult, CompTypeDef, CompValType, CompValTypes, ComponentTypeDecl, ComponentTypeDecls,
    CoreModuleTypeDecl, CoreModuleTypeDecls, CoreTypeDef, InstanceTypeDecl, InstanceTypeDecls,
    PrimValType, RecordField, RecordFields, TypeBound, VariantCase, VariantCases,
};
use crate::core::{FuncType, ImportDesc};
use crate::lexical::{Index, WasmId, WasmString, WasmStrings};

/// Component Model primitive value types.
#[k::constructors(sort = PrimValType, result = k::KResult)]
#[rustfmt::skip]
pub enum PrimValTypeSyntax {
    #[k::syntax("bool")] Bool(),
    #[k::syntax("s8")] S8(),
    #[k::syntax("u8")] U8(),
    #[k::syntax("s16")] S16(),
    #[k::syntax("u16")] U16(),
    #[k::syntax("s32")] S32(),
    #[k::syntax("u32")] U32(),
    #[k::syntax("s64")] S64(),
    #[k::syntax("u64")] U64(),
    #[k::syntax("f32")] F32(),
    #[k::syntax("f64")] F64(),
    #[k::syntax("char")] Char(),
    #[k::syntax("string")] String(),
}

/// Field inside `(record ...)`.
#[k::constructors(sort = RecordField, result = k::KResult)]
#[rustfmt::skip]
pub enum RecordFieldSyntax {
    #[k::syntax("(field {name} {ty})")]
    Field { name: WasmString, ty: CompValType },
}

/// Case inside `(variant ...)`.
#[k::constructors(sort = VariantCase, result = k::KResult)]
#[rustfmt::skip]
pub enum VariantCaseSyntax {
    #[k::syntax("(case {name})")]
    Unit { name: WasmString },
    #[k::syntax("(case {name} {ty})")]
    Payload { name: WasmString, ty: CompValType },
}

/// Compound component value type definitions.
#[k::constructors(sort = CompDefinedType, result = k::KResult)]
#[rustfmt::skip]
pub enum CompDefinedTypeSyntax {
    #[k::syntax("(record {fields})")]
    Record { fields: RecordFields },

    #[k::syntax("(variant {cases})")]
    Variant { cases: VariantCases },

    #[k::syntax("(list {elem})")]
    List { elem: CompValType },

    #[k::syntax("(tuple {elems})")]
    Tuple { elems: CompValTypes },

    #[k::syntax("(flags {names})")]
    Flags { names: WasmStrings },

    #[k::syntax("(enum {names})")]
    Enum { names: WasmStrings },

    #[k::syntax("(option {inner})")]
    Option { inner: CompValType },

    #[k::syntax("(result)")]
    ResultEmpty(),
    #[k::syntax("(result {ok})")]
    ResultOk { ok: CompValType },
    #[k::syntax("(result (error {err}))")]
    ResultErr { err: CompValType },
    #[k::syntax("(result {ok} (error {err}))")]
    ResultOkErr { ok: CompValType, err: CompValType },
}

/// Component function parameter: `(param "name" <valtype>)`.
#[k::constructors(sort = CompParam, result = k::KResult)]
#[rustfmt::skip]
pub enum CompParamSyntax {
    #[k::syntax("(param {name} {ty})")]
    Param { name: WasmString, ty: CompValType },
}

/// Component function result: `(result <valtype>)` or named `(result "name" <valtype>)`.
#[k::constructors(sort = CompResult, result = k::KResult)]
#[rustfmt::skip]
pub enum CompResultSyntax {
    #[k::syntax("(result {ty})")]
    Result { ty: CompValType },
    #[k::syntax("(result {name} {ty})")]
    ResultNamed { name: WasmString, ty: CompValType },
}

/// Component function type: `(func <param>* <result>*)`.
#[k::constructors(sort = CompFuncType, result = k::KResult)]
#[rustfmt::skip]
pub enum CompFuncTypeSyntax {
    #[k::syntax("(func)")]
    FuncEmpty(),
    #[k::syntax("(func {sig})")]
    Func { sig: CompFuncSig },
}

/// Core module type declarations inside `(core type (module ...))`.
#[k::constructors(sort = CoreModuleTypeDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreModuleTypeDeclSyntax {
    #[k::syntax("(type {ty})")]
    Type { ty: FuncType },
    #[k::syntax("(type {id} {ty})")]
    TypeNamed { id: WasmId, ty: FuncType },

    #[k::syntax("(import {module} {name} {desc})")]
    Import {
        module: WasmString,
        name: WasmString,
        desc: ImportDesc,
    },

    #[k::syntax("(export {name} {desc})")]
    Export { name: WasmString, desc: ImportDesc },

    #[k::syntax("(alias outer {count} {idx} (type))")]
    AliasOuterType { count: Index, idx: Index },
    #[k::syntax("(alias outer {count} {idx} (type {id}))")]
    AliasOuterTypeNamed {
        count: Index,
        idx: Index,
        id: WasmId,
    },
}

/// Core module type inside `(core type ...)`.
#[k::constructors(sort = CoreTypeDef, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreTypeDefSyntax {
    #[k::syntax("(module)")]
    ModuleEmpty(),
    #[k::syntax("(module {decls})")]
    Module { decls: CoreModuleTypeDecls },
}

/// Declarations inside a component `(instance ...)` type.
#[k::constructors(sort = InstanceTypeDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum InstanceTypeDeclSyntax {
    #[k::syntax("(core type {ty})")]
    CoreType { ty: CoreTypeDef },
    #[k::syntax("(core type {id} {ty})")]
    CoreTypeNamed { id: WasmId, ty: CoreTypeDef },

    #[k::syntax("(type {ty})")]
    Type { ty: CompTypeDef },
    #[k::syntax("(type {id} {ty})")]
    TypeNamed { id: WasmId, ty: CompTypeDef },

    #[k::syntax("(export {name} {desc})")]
    Export {
        name: CompExternName,
        desc: CompExternDesc,
    },
    #[k::syntax("(export {id} {name} {desc})")]
    ExportNamed {
        id: WasmId,
        name: CompExternName,
        desc: CompExternDesc,
    },
}

/// Declarations inside a component `(component ...)` type.
#[k::constructors(sort = ComponentTypeDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum ComponentTypeDeclSyntax {
    #[k::syntax("(core type {ty})")]
    CoreType { ty: CoreTypeDef },
    #[k::syntax("(core type {id} {ty})")]
    CoreTypeNamed { id: WasmId, ty: CoreTypeDef },

    #[k::syntax("(type {ty})")]
    Type { ty: CompTypeDef },
    #[k::syntax("(type {id} {ty})")]
    TypeNamed { id: WasmId, ty: CompTypeDef },

    #[k::syntax("(import {name} {desc})")]
    Import {
        name: CompExternName,
        desc: CompExternDesc,
    },
    #[k::syntax("(import {id} {name} {desc})")]
    ImportNamed {
        id: WasmId,
        name: CompExternName,
        desc: CompExternDesc,
    },

    #[k::syntax("(export {name} {desc})")]
    Export {
        name: CompExternName,
        desc: CompExternDesc,
    },
    #[k::syntax("(export {id} {name} {desc})")]
    ExportNamed {
        id: WasmId,
        name: CompExternName,
        desc: CompExternDesc,
    },
}

/// Instance and component type definitions.
#[k::constructors(sort = CompTypeDef, result = k::KResult)]
#[rustfmt::skip]
pub enum CompTypeDefSyntax {
    #[k::syntax("(instance)")]
    InstanceEmpty(),
    #[k::syntax("(instance {decls})")]
    Instance { decls: InstanceTypeDecls },

    #[k::syntax("(component)")]
    ComponentEmpty(),
    #[k::syntax("(component {decls})")]
    Component { decls: ComponentTypeDecls },
}

/// Type equality bound `(eq <typeidx>)`.
#[k::constructors(sort = TypeBound, result = k::KResult)]
#[rustfmt::skip]
pub enum TypeBoundEqSyntax {
    #[k::syntax("(eq {idx})")]
    Eq { idx: Index },
}

/// Component extern type descriptions used in imports, exports, and type declarations.
#[k::constructors(sort = CompExternDesc, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternDescSyntax {
    #[k::syntax("(core module (type {idx}))")]
    CoreModuleType { idx: Index },
    #[k::syntax("(core module {id} (type {idx}))")]
    CoreModuleTypeNamed { id: WasmId, idx: Index },
    #[k::syntax("(core module)")]
    CoreModuleInlineEmpty(),
    #[k::syntax("(core module {id})")]
    CoreModuleInlineNamedEmpty { id: WasmId },
    #[k::syntax("(core module {decls})")]
    CoreModuleInline { decls: CoreModuleTypeDecls },
    #[k::syntax("(core module {id} {decls})")]
    CoreModuleInlineNamed {
        id: WasmId,
        decls: CoreModuleTypeDecls,
    },

    #[k::syntax("(func (type {idx}))")]
    FuncType { idx: Index },
    #[k::syntax("(func {id} (type {idx}))")]
    FuncTypeNamed { id: WasmId, idx: Index },
    #[k::syntax("(func)")]
    FuncInlineEmpty(),
    #[k::syntax("(func {id})")]
    FuncInlineNamedEmpty { id: WasmId },
    #[k::syntax("(func {sig})")]
    FuncInline { sig: CompFuncSig },
    #[k::syntax("(func {id} {sig})")]
    FuncInlineNamed { id: WasmId, sig: CompFuncSig },

    #[k::syntax("(value {ty})")]
    Value { ty: CompValType },
    #[k::syntax("(value {id} {ty})")]
    ValueNamed { id: WasmId, ty: CompValType },

    #[k::syntax("(type {bound})")]
    Type { bound: TypeBound },
    #[k::syntax("(type {id} {bound})")]
    TypeNamed { id: WasmId, bound: TypeBound },

    #[k::syntax("(instance (type {idx}))")]
    InstanceType { idx: Index },
    #[k::syntax("(instance {id} (type {idx}))")]
    InstanceTypeNamed { id: WasmId, idx: Index },
    #[k::syntax("(instance)")]
    InstanceInlineEmpty(),
    #[k::syntax("(instance {id})")]
    InstanceInlineNamedEmpty { id: WasmId },
    #[k::syntax("(instance {decls})")]
    InstanceInline { decls: InstanceTypeDecls },
    #[k::syntax("(instance {id} {decls})")]
    InstanceInlineNamed {
        id: WasmId,
        decls: InstanceTypeDecls,
    },

    #[k::syntax("(component (type {idx}))")]
    ComponentType { idx: Index },
    #[k::syntax("(component {id} (type {idx}))")]
    ComponentTypeNamed { id: WasmId, idx: Index },
    #[k::syntax("(component)")]
    ComponentInlineEmpty(),
    #[k::syntax("(component {id})")]
    ComponentInlineNamedEmpty { id: WasmId },
    #[k::syntax("(component {decls})")]
    ComponentInline { decls: ComponentTypeDecls },
    #[k::syntax("(component {id} {decls})")]
    ComponentInlineNamed {
        id: WasmId,
        decls: ComponentTypeDecls,
    },
}
