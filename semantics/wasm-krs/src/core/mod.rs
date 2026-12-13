//! Core WebAssembly concrete WAT syntax, organized into one module per Wasm
//! extension.
//!
//! All extensions contribute constructors to the shared open sorts declared
//! here (`ValType`, `HeapType`, `RefType`, `PlainInstr`, `BlockInstr`,
//! `FoldedInstr`, `ModuleField`, `Module`, etc.).
//!
//! Space-separated sequences use right-recursive non-empty constructors rather
//! than `#[k::syntax_list(separator = "")]` so `krs-unparse` never emits
//! internal `.Sort` terminators on adjacent or empty lists and every document
//! round-trips cleanly (`parse -> unparse -> parse`).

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
use crate::{ScriptCmd, ScriptCmdSort};

k::sorts! {
    // Non-empty space-separated sequence of value types.
    ValTypes;
    // Global type (`ValType` or `(mut ValType)`).
    GlobalType;
    // Core WebAssembly value types.
    ValType: GlobalType + ValTypes;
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

    // Telescoping non-empty body/content/spec/inner sorts for `(func ...)`.
    FuncInner;
    FuncSpec: FuncInner;
    FuncContent: FuncSpec;
    FuncBody: FuncContent;
    // Telescoping non-empty spec/inner sorts for `(table ...)`, `(memory ...)`, `(global ...)`.
    TableInner;
    TableSpec: TableInner;
    MemoryInner;
    MemorySpec: MemoryInner;
    GlobalInner;
    GlobalSpec: GlobalInner;

    // Non-empty block/loop/if body with optional leading `TypeUse`.
    BlockBody;
    // Everything after `block [$label]` / `loop [$label]`: optional `BlockBody` + `BlockEnd`.
    BlockTail;
    // Everything after `if [$label]`: optional `BlockBody` + `IfEnd`.
    IfTail;
    // Closing part of a linear `if`: either `BlockEnd` or `ElsePart`.
    IfEnd: IfTail;
    // Closing `end` or `end $label` of a linear structured block.
    BlockEnd: BlockTail + IfEnd;
    // `else [$label] [body] end [$label]` tail of a linear `if`.
    ElsePart: IfEnd;
    // Non-empty prefix of a folded `if`: `TypeUse`, `FoldedInstrs`, or `TypeUse FoldedInstrs`.
    FoldedIfPrefix;
    // `(then ...)` with optional `(else ...)` tail of a folded `if`.
    FoldedIfTail;
    // `(then [instrs])` branch of a folded `if`.
    FoldedThen: FoldedIfTail;
    // `(else [instrs])` branch of a folded `if`.
    FoldedElse;

    // Non-empty concrete WAT type use (`(type idx)`, params, results, or combinations).
    TypeUse: BlockBody + FoldedIfPrefix + FuncContent;
    // Non-empty inline parameter/result signature (`Params`, `Results`, or `Params Results`).
    ParamsResults: TypeUse;
    // Non-empty sequence of `(param ...)` declarations.
    Params: ParamsResults;
    // Single `(param ...)` declaration.
    ParamDecl: Params;
    // Non-empty sequence of `(result ...)` declarations.
    Results: ParamsResults;
    // Single `(result ...)` declaration.
    ResultDecl: Results;
    // Non-empty sequence of `(local ...)` declarations.
    Locals: FuncBody;
    // Single `(local ...)` declaration.
    LocalDecl: Locals;
    // Non-empty sequence of inline `(export "name")` abbreviations.
    InlineExports: FuncInner;
    // Single inline `(export "name")` abbreviation.
    InlineExport: InlineExports;

    // Non-empty memory argument immediate sequence (`offset=N`, `align=N`).
    MemArg;
    // Single memory-argument attribute (`offset=N` or `align=N`).
    MemArgAttr: MemArg;
    // Memory load/store opcode keyword (paired with optional `MemArg` in `mvp`).
    LoadStoreOp;

    // Element segment list / item forms.
    ElemList;
    // Non-empty sequence of element segment items.
    ElemItems;
    // Element item expression (`(item ...)` or folded instruction).
    ElemItem: ElemItems;
    // Offset expression (`(offset ...)` or folded instruction).
    OffsetExpr;

    // Non-empty sequence of Core Wasm instructions.
    Instrs: BlockBody + FuncBody;
    // Non-empty sequence of folded WAT instructions (operands of a folded instruction).
    FoldedInstrs: FoldedIfPrefix;
    // Any Core Wasm instruction (plain, block, or folded).
    Instr: Instrs;
    // Non-block plain WAT instructions. Every extension adds its instructions
    // here and automatically inherits folded S-expression syntax via `folded`.
    PlainInstr: Instr;
    // Structured block instructions in linear WAT (`block`, `loop`, `if`/`else`/`end`).
    BlockInstr: Instr;
    // Folded S-expression WAT instructions (`(i32.add (i32.const 1) (i32.const 2))`).
    FoldedInstr: Instr + FoldedInstrs + OffsetExpr + ElemItem;

    // Non-empty sequence of Core Wasm module fields.
    ModuleFields;
    // Top-level field inside a Core Wasm `(module ...)`.
    ModuleField: ModuleFields;
    // Non-empty sequence of payload items inside a `(@custom ...)` annotation.
    AnnotationPayloads;
    // Payload item inside a `(@custom ...)` annotation.
    AnnotationPayload: AnnotationPayloads;
    // Custom annotation (`(@custom "name" ...)`).
    CustomAnnotation: ModuleField;
    // Core Wasm module.
    Module: ScriptCmd + AnnotationPayload;
}

/// Non-empty sequence of value types (`ValType+`).
#[k::constructors(sort = ValTypes, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ValTypesSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ValType, tail: ValTypes },
}

/// Non-empty sequence of `(param ...)` declarations (`ParamDecl+`).
#[k::constructors(sort = Params, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ParamsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ParamDecl, tail: Params },
}

/// Non-empty sequence of `(result ...)` declarations (`ResultDecl+`).
#[k::constructors(sort = Results, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ResultsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ResultDecl, tail: Results },
}

/// Non-empty sequence of `(local ...)` declarations (`LocalDecl+`).
#[k::constructors(sort = Locals, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum LocalsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: LocalDecl, tail: Locals },
}

/// Non-empty sequence of inline `(export "...")` abbreviations (`InlineExport+`).
#[k::constructors(sort = InlineExports, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum InlineExportsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: InlineExport, tail: InlineExports },
}

/// Non-empty memory argument immediate sequence (`MemArgAttr+`).
#[k::constructors(sort = MemArg, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum MemArgSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: MemArgAttr, tail: MemArg },
}

/// Non-empty sequence of Core Wasm instructions (`Instr+`).
#[k::constructors(sort = Instrs, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum InstrsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: Instr, tail: Instrs },
}

/// Non-empty sequence of folded WAT instructions (`FoldedInstr+`).
#[k::constructors(sort = FoldedInstrs, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum FoldedInstrsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: FoldedInstr, tail: FoldedInstrs },
}

/// Non-empty sequence of element segment items (`ElemItem+`).
#[k::constructors(sort = ElemItems, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ElemItemsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ElemItem, tail: ElemItems },
}

/// Non-empty sequence of Core Wasm module fields (`ModuleField+`).
#[k::constructors(sort = ModuleFields, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ModuleFieldsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ModuleField, tail: ModuleFields },
}

/// Non-empty sequence of payload items inside a `(@custom ...)` annotation (`AnnotationPayload+`).
#[k::constructors(sort = AnnotationPayloads, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum AnnotationPayloadsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: AnnotationPayload, tail: AnnotationPayloads },
}

/// Combined params + results when both are present.
#[k::constructors(sort = ParamsResults, result = k::KResult)]
#[rustfmt::skip]
pub enum ParamsResultsSyntax {
    #[k::syntax("{params} {results}")]
    Both { params: Params, results: Results },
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
    /// Empty anonymous parameter list: `(param)`.
    #[k::syntax("(param)")]
    Empty(),
    /// Named single parameter: `(param $x i32)`.
    #[k::syntax("(param {id} {ty})")]
    Named { id: WasmId, ty: ValType },
    /// Anonymous parameter list: `(param i32 i64)`.
    #[k::syntax("(param {tys})")]
    Anon { tys: ValTypes },
}

#[k::constructors(sort = ResultDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum ResultDeclSyntax {
    /// Empty result type list: `(result)`.
    #[k::syntax("(result)")]
    Empty(),
    /// Result type list: `(result i32)` or `(result i32 i64)`.
    #[k::syntax("(result {tys})")]
    Result { tys: ValTypes },
}

#[k::constructors(sort = LocalDecl, result = k::KResult)]
#[rustfmt::skip]
pub enum LocalDeclSyntax {
    /// Empty anonymous local list: `(local)`.
    #[k::syntax("(local)")]
    Empty(),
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
