//! Core WebAssembly concrete WAT syntax, organized into one module per Wasm
//! extension.
//!
//! All extensions contribute constructors to the shared open sorts declared
//! here (`ValType`, `HeapType`, `RefType`, `PlainInstr`, `BlockInstr`,
//! `FoldedInstr`, `ModuleField`, `Module`, etc.).

pub mod annotations;
pub mod bulk_memory;
pub mod folded;
pub mod multi_value;
pub mod mvp;
pub mod reference_types;
pub mod saturating_f2i;
pub mod sign_extension;
pub mod tail_call;

use crate::lexical::{NatLit, WasmId, WasmString};
use crate::{WasmDocument, WasmDocumentSort};

k::sorts! {
    // Global type (`ValType` or `(mut ValType)`).
    GlobalType;
    // Core WebAssembly value types.
    ValType: GlobalType;
    // Numeric value types (`i32`, `i64`, `f32`, `f64`).
    NumType: ValType;
    // Heap types (`func`, `extern`, ...).
    HeapType;
    // Reference value types (`funcref`, `externref`, ...).
    RefType: ValType;

    // Memory type (`Limits`).
    MemType;
    // Memory / table limits (`min` or `min max`).
    Limits: MemType;
    // Table type (`Limits RefType`).
    TableType;
    // Function type signature (`(func ...)`).
    FuncType;
    // Import descriptor (`(func ...)`, `(table ...)`, `(memory ...)`, `(global ...)`).
    ImportDesc;
    // Export descriptor (`(func idx)`, `(table idx)`, `(memory idx)`, `(global idx)`).
    ExportDesc;

    // Single `(param ...)` declaration.
    ParamDecl;
    // Single `(result ...)` declaration.
    ResultDecl;
    // Single `(local ...)` declaration.
    LocalDecl;
    // Single inline `(export "name")` abbreviation.
    InlineExport;
    // Concrete WAT type use (`(type idx)`, params, results, or combinations).
    TypeUse;

    // Single memory-argument attribute (`offset=N` or `align=N`).
    MemArgAttr;

    // Element segment list / item forms.
    ElemList;
    // Element item expression (`(item ...)` or folded instruction).
    ElemItem;
    // Offset expression (`(offset ...)` or folded instruction).
    OffsetExpr;

    // Any Core Wasm instruction (plain, block, or folded).
    Instr;
    // Non-block plain WAT instructions. Every extension adds its instructions
    // here and automatically inherits folded S-expression syntax via `folded`.
    PlainInstr: Instr;
    // Structured block instructions in linear WAT (`block`, `loop`, `if`/`else`/`end`).
    BlockInstr: Instr;
    // Folded S-expression WAT instructions (`(i32.add (i32.const 1) (i32.const 2))`).
    FoldedInstr: Instr + OffsetExpr + ElemItem;

    // Top-level field inside a Core Wasm `(module ...)`.
    ModuleField;
    // Payload item inside a `(@custom ...)` annotation.
    AnnotationPayload;
    // Custom annotation (`(@custom "name" ...)`).
    CustomAnnotation: ModuleField;
    // Core Wasm module.
    Module: WasmDocument + AnnotationPayload;
}

/// Space-separated list of value types.
#[k::syntax_list(separator = "")]
pub enum ValTypes {
    Cons { head: ValType, tail: ValTypes },
    Nil(),
}

/// Space-separated list of `(param ...)` declarations.
#[k::syntax_list(separator = "")]
pub enum Params {
    Cons { head: ParamDecl, tail: Params },
    Nil(),
}

/// Space-separated list of `(result ...)` declarations.
#[k::syntax_list(separator = "")]
pub enum Results {
    Cons { head: ResultDecl, tail: Results },
    Nil(),
}

/// Non-empty space-separated list of `(result ...)` declarations (used by typed `select`).
#[k::syntax_list(separator = "", non_empty)]
pub enum NeResults {
    Cons { head: ResultDecl, tail: NeResults },
    Nil(),
}

/// Space-separated list of `(local ...)` declarations.
#[k::syntax_list(separator = "")]
pub enum Locals {
    Cons { head: LocalDecl, tail: Locals },
    Nil(),
}

/// Space-separated list of inline `(export "...")` abbreviations.
#[k::syntax_list(separator = "")]
pub enum InlineExports {
    Cons {
        head: InlineExport,
        tail: InlineExports,
    },
    Nil(),
}

/// Memory argument immediate list (`offset=N`, `align=N`, or omitted).
#[k::syntax_list(separator = "")]
pub enum MemArg {
    Cons { head: MemArgAttr, tail: MemArg },
    Nil(),
}

/// Space-separated list of Core Wasm instructions.
#[k::syntax_list(separator = "")]
pub enum Instrs {
    Cons { head: Instr, tail: Instrs },
    Nil(),
}

/// Space-separated list of folded WAT instructions (operands of a folded instruction).
#[k::syntax_list(separator = "")]
pub enum FoldedInstrs {
    Cons {
        head: FoldedInstr,
        tail: FoldedInstrs,
    },
    Nil(),
}

/// Space-separated list of element segment items.
#[k::syntax_list(separator = "")]
pub enum ElemItems {
    Cons { head: ElemItem, tail: ElemItems },
    Nil(),
}

/// Space-separated list of Core Wasm module fields.
#[k::syntax_list(separator = "")]
pub enum ModuleFields {
    Cons {
        head: ModuleField,
        tail: ModuleFields,
    },
    Nil(),
}

/// Space-separated list of payload items inside a `(@custom ...)` annotation.
#[k::syntax_list(separator = "")]
pub enum AnnotationPayloads {
    Cons {
        head: AnnotationPayload,
        tail: AnnotationPayloads,
    },
    Nil(),
}

/// Memory argument immediate attributes (`offset=N`, `align=N`).
#[k::constructors(sort = MemArgAttr, result = k::KResult)]
#[rustfmt::skip]
pub enum MemArgAttrSyntax {
    #[k::syntax("offset={offset}")]
    Offset { offset: NatLit },
    #[k::syntax("align={align}")]
    Align { align: NatLit },
}

/// Parameter, result, and local declaration clauses used across core Wasm.
#[k::constructors(sort = ParamDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum ParamDeclSyntax {
    /// Named single parameter: `(param $x i32)`.
    #[k::syntax("(param {id} {ty})")]
    Named { id: WasmId, ty: ValType },
    /// Anonymous parameter list: `(param i32 i64)` or `(param)`.
    #[k::syntax("(param {tys})")]
    Anon { tys: ValTypes },
}

#[k::constructors(sort = ResultDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum ResultDeclSyntax {
    /// Result type list: `(result i32)` or `(result i32 i64)`.
    #[k::syntax("(result {tys})")]
    Result { tys: ValTypes },
}

#[k::constructors(sort = LocalDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum LocalDeclSyntax {
    /// Named single local: `(local $tmp i32)`.
    #[k::syntax("(local {id} {ty})")]
    Named { id: WasmId, ty: ValType },
    /// Anonymous local list: `(local i32 i64)`.
    #[k::syntax("(local {tys})")]
    Anon { tys: ValTypes },
}

#[k::constructors(sort = InlineExport, result = k::KResult)]
#[rustfmt::skip]
pub enum InlineExportSyntax {
    /// Inline export abbreviation: `(export "name")`.
    #[k::syntax("(export {name})")]
    Export { name: WasmString },
}
