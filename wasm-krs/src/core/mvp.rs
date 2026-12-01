//! WebAssembly 1.0 MVP concrete WAT syntax (including `mutable-global`).
//!
//! Covers numeric value types (`i32`, `i64`, `f32`, `f64`), core module types
//! and sections (with concrete WAT abbreviations for inline imports, inline
//! exports, inline elem/data, and optional `$id` binders), structured linear
//! control flow (`block`, `loop`, `if`/`else`/`end`), and all MVP plain
//! instructions.

use crate::core::{
    BlockInstr, ExportDesc, FuncType, GlobalType, ImportDesc, InlineExports, Instrs, Limits,
    Locals, MemArg, MemType, Module, ModuleField, ModuleFields, NumType, OffsetExpr, Params,
    PlainInstr, RefType, Results, TableType, TypeUse, ValType,
};
use crate::lexical::{
    FloatVal, Index, Indices, IntVal, NatLit, NeIndices, WasmId, WasmString, WasmStrings,
};

/// Core Wasm numeric value types.
#[k::constructors(sort = NumType, result = k::KResult)]
#[rustfmt::skip]
pub enum NumTypeSyntax {
    #[k::syntax("i32")] I32(),
    #[k::syntax("i64")] I64(),
    #[k::syntax("f32")] F32(),
    #[k::syntax("f64")] F64(),
}

/// Limits on memory or table sizes: `min` or `min max`.
#[k::constructors(sort = Limits, result = k::KResult)]
#[rustfmt::skip]
pub enum LimitsSyntax {
    #[k::syntax("{min}")]
    Min { min: NatLit },
    #[k::syntax("{min} {max}")]
    MinMax { min: NatLit, max: NatLit },
}

/// Mutable global type (`(mut <valtype>)`); immutable globals use `ValType` directly.
#[k::constructors(sort = GlobalType, result = k::KResult)]
#[rustfmt::skip]
pub enum GlobalTypeSyntax {
    #[k::syntax("(mut {ty})")]
    Mut { ty: ValType },
}

/// Table type: `<limits> <reftype>`.
#[k::constructors(sort = TableType, result = k::KResult)]
#[rustfmt::skip]
pub enum TableTypeSyntax {
    #[k::syntax("{limits} {reftype}")]
    Table { limits: Limits, reftype: RefType },
}

/// Function type: `(func <param>* <result>*)`.
#[k::constructors(sort = FuncType, result = k::KResult)]
#[rustfmt::skip]
pub enum FuncTypeSyntax {
    #[k::syntax("(func {params} {results})")]
    Func { params: Params, results: Results },
}

/// Structured linear control instructions (`block`, `loop`, `if`/`else`/`end`).
#[k::constructors(sort = BlockInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpBlockInstr {
    #[k::syntax("block {ty} {body} end")]
    Block { ty: TypeUse, body: Instrs },
    #[k::syntax("block {label} {ty} {body} end")]
    BlockNamed { label: WasmId, ty: TypeUse, body: Instrs },
    #[k::syntax("block {label} {ty} {body} end {end_label}")]
    BlockNamedEnd {
        label: WasmId,
        ty: TypeUse,
        body: Instrs,
        end_label: WasmId,
    },

    #[k::syntax("loop {ty} {body} end")]
    Loop { ty: TypeUse, body: Instrs },
    #[k::syntax("loop {label} {ty} {body} end")]
    LoopNamed { label: WasmId, ty: TypeUse, body: Instrs },
    #[k::syntax("loop {label} {ty} {body} end {end_label}")]
    LoopNamedEnd {
        label: WasmId,
        ty: TypeUse,
        body: Instrs,
        end_label: WasmId,
    },

    #[k::syntax("if {ty} {then_body} end")]
    If { ty: TypeUse, then_body: Instrs },
    #[k::syntax("if {label} {ty} {then_body} end")]
    IfNamed { label: WasmId, ty: TypeUse, then_body: Instrs },
    #[k::syntax("if {label} {ty} {then_body} end {end_label}")]
    IfNamedEnd {
        label: WasmId,
        ty: TypeUse,
        then_body: Instrs,
        end_label: WasmId,
    },

    #[k::syntax("if {ty} {then_body} else {else_body} end")]
    IfElse {
        ty: TypeUse,
        then_body: Instrs,
        else_body: Instrs,
    },
    #[k::syntax("if {label} {ty} {then_body} else {else_body} end")]
    IfElseNamed {
        label: WasmId,
        ty: TypeUse,
        then_body: Instrs,
        else_body: Instrs,
    },
    #[k::syntax("if {label} {ty} {then_body} else {else_label} {else_body} end")]
    IfElseNamedElse {
        label: WasmId,
        ty: TypeUse,
        then_body: Instrs,
        else_label: WasmId,
        else_body: Instrs,
    },
    #[k::syntax("if {label} {ty} {then_body} else {else_body} end {end_label}")]
    IfElseNamedEnd {
        label: WasmId,
        ty: TypeUse,
        then_body: Instrs,
        else_body: Instrs,
        end_label: WasmId,
    },
    #[k::syntax("if {label} {ty} {then_body} else {else_label} {else_body} end {end_label}")]
    IfElseNamedBoth {
        label: WasmId,
        ty: TypeUse,
        then_body: Instrs,
        else_label: WasmId,
        else_body: Instrs,
        end_label: WasmId,
    },
}

/// Core Wasm 1.0 MVP plain instructions.
#[k::constructors(sort = PlainInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpInstr {
    // -- Control --
    #[k::syntax("unreachable")] Unreachable(),
    #[k::syntax("nop")] Nop(),
    #[k::syntax("br {label}")] Br { label: Index },
    #[k::syntax("br_if {label}")] BrIf { label: Index },
    #[k::syntax("br_table {targets}")] BrTable { targets: NeIndices },
    #[k::syntax("return")] Return(),
    #[k::syntax("call {func}")] Call { func: Index },
    #[k::syntax("call_indirect {ty}")] CallIndirect { ty: TypeUse },

    // -- Parametric --
    #[k::syntax("drop")] Drop(),
    #[k::syntax("select")] Select(),

    // -- Variable --
    #[k::syntax("local.get {local}")] LocalGet { local: Index },
    #[k::syntax("local.set {local}")] LocalSet { local: Index },
    #[k::syntax("local.tee {local}")] LocalTee { local: Index },
    #[k::syntax("global.get {global}")] GlobalGet { global: Index },
    #[k::syntax("global.set {global}")] GlobalSet { global: Index },

    // -- Memory --
    #[k::syntax("i32.load {memarg}")] I32Load { memarg: MemArg },
    #[k::syntax("i64.load {memarg}")] I64Load { memarg: MemArg },
    #[k::syntax("f32.load {memarg}")] F32Load { memarg: MemArg },
    #[k::syntax("f64.load {memarg}")] F64Load { memarg: MemArg },
    #[k::syntax("i32.load8_s {memarg}")] I32Load8S { memarg: MemArg },
    #[k::syntax("i32.load8_u {memarg}")] I32Load8U { memarg: MemArg },
    #[k::syntax("i32.load16_s {memarg}")] I32Load16S { memarg: MemArg },
    #[k::syntax("i32.load16_u {memarg}")] I32Load16U { memarg: MemArg },
    #[k::syntax("i64.load8_s {memarg}")] I64Load8S { memarg: MemArg },
    #[k::syntax("i64.load8_u {memarg}")] I64Load8U { memarg: MemArg },
    #[k::syntax("i64.load16_s {memarg}")] I64Load16S { memarg: MemArg },
    #[k::syntax("i64.load16_u {memarg}")] I64Load16U { memarg: MemArg },
    #[k::syntax("i64.load32_s {memarg}")] I64Load32S { memarg: MemArg },
    #[k::syntax("i64.load32_u {memarg}")] I64Load32U { memarg: MemArg },

    #[k::syntax("i32.store {memarg}")] I32Store { memarg: MemArg },
    #[k::syntax("i64.store {memarg}")] I64Store { memarg: MemArg },
    #[k::syntax("f32.store {memarg}")] F32Store { memarg: MemArg },
    #[k::syntax("f64.store {memarg}")] F64Store { memarg: MemArg },
    #[k::syntax("i32.store8 {memarg}")] I32Store8 { memarg: MemArg },
    #[k::syntax("i32.store16 {memarg}")] I32Store16 { memarg: MemArg },
    #[k::syntax("i64.store8 {memarg}")] I64Store8 { memarg: MemArg },
    #[k::syntax("i64.store16 {memarg}")] I64Store16 { memarg: MemArg },
    #[k::syntax("i64.store32 {memarg}")] I64Store32 { memarg: MemArg },

    #[k::syntax("memory.size")] MemorySize(),
    #[k::syntax("memory.grow")] MemoryGrow(),

    // -- Constants --
    #[k::syntax("i32.const {value}")] I32Const { value: IntVal },
    #[k::syntax("i64.const {value}")] I64Const { value: IntVal },
    #[k::syntax("f32.const {value}")] F32Const { value: FloatVal },
    #[k::syntax("f64.const {value}")] F64Const { value: FloatVal },

    // -- i32 test & comparison --
    #[k::syntax("i32.eqz")] I32Eqz(),
    #[k::syntax("i32.eq")] I32Eq(),
    #[k::syntax("i32.ne")] I32Ne(),
    #[k::syntax("i32.lt_s")] I32LtS(),
    #[k::syntax("i32.lt_u")] I32LtU(),
    #[k::syntax("i32.gt_s")] I32GtS(),
    #[k::syntax("i32.gt_u")] I32GtU(),
    #[k::syntax("i32.le_s")] I32LeS(),
    #[k::syntax("i32.le_u")] I32LeU(),
    #[k::syntax("i32.ge_s")] I32GeS(),
    #[k::syntax("i32.ge_u")] I32GeU(),

    // -- i64 test & comparison --
    #[k::syntax("i64.eqz")] I64Eqz(),
    #[k::syntax("i64.eq")] I64Eq(),
    #[k::syntax("i64.ne")] I64Ne(),
    #[k::syntax("i64.lt_s")] I64LtS(),
    #[k::syntax("i64.lt_u")] I64LtU(),
    #[k::syntax("i64.gt_s")] I64GtS(),
    #[k::syntax("i64.gt_u")] I64GtU(),
    #[k::syntax("i64.le_s")] I64LeS(),
    #[k::syntax("i64.le_u")] I64LeU(),
    #[k::syntax("i64.ge_s")] I64GeS(),
    #[k::syntax("i64.ge_u")] I64GeU(),

    // -- f32 comparison --
    #[k::syntax("f32.eq")] F32Eq(),
    #[k::syntax("f32.ne")] F32Ne(),
    #[k::syntax("f32.lt")] F32Lt(),
    #[k::syntax("f32.gt")] F32Gt(),
    #[k::syntax("f32.le")] F32Le(),
    #[k::syntax("f32.ge")] F32Ge(),

    // -- f64 comparison --
    #[k::syntax("f64.eq")] F64Eq(),
    #[k::syntax("f64.ne")] F64Ne(),
    #[k::syntax("f64.lt")] F64Lt(),
    #[k::syntax("f64.gt")] F64Gt(),
    #[k::syntax("f64.le")] F64Le(),
    #[k::syntax("f64.ge")] F64Ge(),

    // -- i32 arithmetic & bitwise --
    #[k::syntax("i32.clz")] I32Clz(),
    #[k::syntax("i32.ctz")] I32Ctz(),
    #[k::syntax("i32.popcnt")] I32Popcnt(),
    #[k::syntax("i32.add")] I32Add(),
    #[k::syntax("i32.sub")] I32Sub(),
    #[k::syntax("i32.mul")] I32Mul(),
    #[k::syntax("i32.div_s")] I32DivS(),
    #[k::syntax("i32.div_u")] I32DivU(),
    #[k::syntax("i32.rem_s")] I32RemS(),
    #[k::syntax("i32.rem_u")] I32RemU(),
    #[k::syntax("i32.and")] I32And(),
    #[k::syntax("i32.or")] I32Or(),
    #[k::syntax("i32.xor")] I32Xor(),
    #[k::syntax("i32.shl")] I32Shl(),
    #[k::syntax("i32.shr_s")] I32ShrS(),
    #[k::syntax("i32.shr_u")] I32ShrU(),
    #[k::syntax("i32.rotl")] I32Rotl(),
    #[k::syntax("i32.rotr")] I32Rotr(),

    // -- i64 arithmetic & bitwise --
    #[k::syntax("i64.clz")] I64Clz(),
    #[k::syntax("i64.ctz")] I64Ctz(),
    #[k::syntax("i64.popcnt")] I64Popcnt(),
    #[k::syntax("i64.add")] I64Add(),
    #[k::syntax("i64.sub")] I64Sub(),
    #[k::syntax("i64.mul")] I64Mul(),
    #[k::syntax("i64.div_s")] I64DivS(),
    #[k::syntax("i64.div_u")] I64DivU(),
    #[k::syntax("i64.rem_s")] I64RemS(),
    #[k::syntax("i64.rem_u")] I64RemU(),
    #[k::syntax("i64.and")] I64And(),
    #[k::syntax("i64.or")] I64Or(),
    #[k::syntax("i64.xor")] I64Xor(),
    #[k::syntax("i64.shl")] I64Shl(),
    #[k::syntax("i64.shr_s")] I64ShrS(),
    #[k::syntax("i64.shr_u")] I64ShrU(),
    #[k::syntax("i64.rotl")] I64Rotl(),
    #[k::syntax("i64.rotr")] I64Rotr(),

    // -- f32 arithmetic --
    #[k::syntax("f32.abs")] F32Abs(),
    #[k::syntax("f32.neg")] F32Neg(),
    #[k::syntax("f32.ceil")] F32Ceil(),
    #[k::syntax("f32.floor")] F32Floor(),
    #[k::syntax("f32.trunc")] F32Trunc(),
    #[k::syntax("f32.nearest")] F32Nearest(),
    #[k::syntax("f32.sqrt")] F32Sqrt(),
    #[k::syntax("f32.add")] F32Add(),
    #[k::syntax("f32.sub")] F32Sub(),
    #[k::syntax("f32.mul")] F32Mul(),
    #[k::syntax("f32.div")] F32Div(),
    #[k::syntax("f32.min")] F32Min(),
    #[k::syntax("f32.max")] F32Max(),
    #[k::syntax("f32.copysign")] F32Copysign(),

    // -- f64 arithmetic --
    #[k::syntax("f64.abs")] F64Abs(),
    #[k::syntax("f64.neg")] F64Neg(),
    #[k::syntax("f64.ceil")] F64Ceil(),
    #[k::syntax("f64.floor")] F64Floor(),
    #[k::syntax("f64.trunc")] F64Trunc(),
    #[k::syntax("f64.nearest")] F64Nearest(),
    #[k::syntax("f64.sqrt")] F64Sqrt(),
    #[k::syntax("f64.add")] F64Add(),
    #[k::syntax("f64.sub")] F64Sub(),
    #[k::syntax("f64.mul")] F64Mul(),
    #[k::syntax("f64.div")] F64Div(),
    #[k::syntax("f64.min")] F64Min(),
    #[k::syntax("f64.max")] F64Max(),
    #[k::syntax("f64.copysign")] F64Copysign(),

    // -- Conversions & reinterpretations --
    #[k::syntax("i32.wrap_i64")] I32WrapI64(),
    #[k::syntax("i32.trunc_f32_s")] I32TruncF32S(),
    #[k::syntax("i32.trunc_f32_u")] I32TruncF32U(),
    #[k::syntax("i32.trunc_f64_s")] I32TruncF64S(),
    #[k::syntax("i32.trunc_f64_u")] I32TruncF64U(),
    #[k::syntax("i64.extend_i32_s")] I64ExtendI32S(),
    #[k::syntax("i64.extend_i32_u")] I64ExtendI32U(),
    #[k::syntax("i64.trunc_f32_s")] I64TruncF32S(),
    #[k::syntax("i64.trunc_f32_u")] I64TruncF32U(),
    #[k::syntax("i64.trunc_f64_s")] I64TruncF64S(),
    #[k::syntax("i64.trunc_f64_u")] I64TruncF64U(),
    #[k::syntax("f32.convert_i32_s")] F32ConvertI32S(),
    #[k::syntax("f32.convert_i32_u")] F32ConvertI32U(),
    #[k::syntax("f32.convert_i64_s")] F32ConvertI64S(),
    #[k::syntax("f32.convert_i64_u")] F32ConvertI64U(),
    #[k::syntax("f32.demote_f64")] F32DemoteF64(),
    #[k::syntax("f64.convert_i32_s")] F64ConvertI32S(),
    #[k::syntax("f64.convert_i32_u")] F64ConvertI32U(),
    #[k::syntax("f64.convert_i64_s")] F64ConvertI64S(),
    #[k::syntax("f64.convert_i64_u")] F64ConvertI64U(),
    #[k::syntax("f64.promote_f32")] F64PromoteF32(),
    #[k::syntax("i32.reinterpret_f32")] I32ReinterpretF32(),
    #[k::syntax("i64.reinterpret_f64")] I64ReinterpretF64(),
    #[k::syntax("f32.reinterpret_i32")] F32ReinterpretI32(),
    #[k::syntax("f64.reinterpret_i64")] F64ReinterpretI64(),
}

/// Import descriptors inside `(import "mod" "name" <desc>)`.
#[k::constructors(sort = ImportDesc, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpImportDesc {
    #[k::syntax("(func {ty})")]
    Func { ty: TypeUse },
    #[k::syntax("(func {id} {ty})")]
    FuncNamed { id: WasmId, ty: TypeUse },

    #[k::syntax("(table {ty})")]
    Table { ty: TableType },
    #[k::syntax("(table {id} {ty})")]
    TableNamed { id: WasmId, ty: TableType },

    #[k::syntax("(memory {ty})")]
    Memory { ty: MemType },
    #[k::syntax("(memory {id} {ty})")]
    MemoryNamed { id: WasmId, ty: MemType },

    #[k::syntax("(global {ty})")]
    Global { ty: GlobalType },
    #[k::syntax("(global {id} {ty})")]
    GlobalNamed { id: WasmId, ty: GlobalType },
}

/// Export descriptors inside `(export "name" <desc>)`.
#[k::constructors(sort = ExportDesc, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpExportDesc {
    #[k::syntax("(func {idx})")]
    Func { idx: Index },
    #[k::syntax("(table {idx})")]
    Table { idx: Index },
    #[k::syntax("(memory {idx})")]
    Memory { idx: Index },
    #[k::syntax("(global {idx})")]
    Global { idx: Index },
}

/// Explicit offset expression: `(offset <instr>*)`.
/// Folded instructions are also `OffsetExpr` via `impl OffsetExpr for FoldedInstr`.
#[k::constructors(sort = OffsetExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum OffsetExprSyntax {
    #[k::syntax("(offset {expr})")]
    Offset { expr: Instrs },
}

/// Core Wasm 1.0 MVP module fields (including concrete WAT inline abbreviations).
#[k::constructors(sort = ModuleField, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpModuleField {
    // -- Types --
    #[k::syntax("(type {ty})")]
    Type { ty: FuncType },
    #[k::syntax("(type {id} {ty})")]
    TypeNamed { id: WasmId, ty: FuncType },

    // -- Imports --
    #[k::syntax("(import {module} {name} {desc})")]
    Import {
        module: WasmString,
        name: WasmString,
        desc: ImportDesc,
    },

    // -- Functions (defined and inline-imported) --
    #[k::syntax("(func {exports} {ty} {locals} {body})")]
    Func {
        exports: InlineExports,
        ty: TypeUse,
        locals: Locals,
        body: Instrs,
    },
    #[k::syntax("(func {id} {exports} {ty} {locals} {body})")]
    FuncNamed {
        id: WasmId,
        exports: InlineExports,
        ty: TypeUse,
        locals: Locals,
        body: Instrs,
    },
    #[k::syntax("(func {exports} (import {module} {name}) {ty})")]
    FuncImport {
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: TypeUse,
    },
    #[k::syntax("(func {id} {exports} (import {module} {name}) {ty})")]
    FuncImportNamed {
        id: WasmId,
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: TypeUse,
    },

    // -- Tables (defined, inline-imported, and inline-elem) --
    #[k::syntax("(table {exports} {ty})")]
    Table {
        exports: InlineExports,
        ty: TableType,
    },
    #[k::syntax("(table {id} {exports} {ty})")]
    TableNamed {
        id: WasmId,
        exports: InlineExports,
        ty: TableType,
    },
    #[k::syntax("(table {exports} (import {module} {name}) {ty})")]
    TableImport {
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: TableType,
    },
    #[k::syntax("(table {id} {exports} (import {module} {name}) {ty})")]
    TableImportNamed {
        id: WasmId,
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: TableType,
    },
    #[k::syntax("(table {exports} {reftype} (elem {funcs}))")]
    TableInlineElem {
        exports: InlineExports,
        reftype: RefType,
        funcs: Indices,
    },
    #[k::syntax("(table {id} {exports} {reftype} (elem {funcs}))")]
    TableInlineElemNamed {
        id: WasmId,
        exports: InlineExports,
        reftype: RefType,
        funcs: Indices,
    },

    // -- Memories (defined, inline-imported, and inline-data) --
    #[k::syntax("(memory {exports} {ty})")]
    Memory {
        exports: InlineExports,
        ty: MemType,
    },
    #[k::syntax("(memory {id} {exports} {ty})")]
    MemoryNamed {
        id: WasmId,
        exports: InlineExports,
        ty: MemType,
    },
    #[k::syntax("(memory {exports} (import {module} {name}) {ty})")]
    MemoryImport {
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: MemType,
    },
    #[k::syntax("(memory {id} {exports} (import {module} {name}) {ty})")]
    MemoryImportNamed {
        id: WasmId,
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: MemType,
    },
    #[k::syntax("(memory {exports} (data {data}))")]
    MemoryInlineData {
        exports: InlineExports,
        data: WasmStrings,
    },
    #[k::syntax("(memory {id} {exports} (data {data}))")]
    MemoryInlineDataNamed {
        id: WasmId,
        exports: InlineExports,
        data: WasmStrings,
    },

    // -- Globals (defined and inline-imported) --
    #[k::syntax("(global {exports} {ty} {init})")]
    Global {
        exports: InlineExports,
        ty: GlobalType,
        init: Instrs,
    },
    #[k::syntax("(global {id} {exports} {ty} {init})")]
    GlobalNamed {
        id: WasmId,
        exports: InlineExports,
        ty: GlobalType,
        init: Instrs,
    },
    #[k::syntax("(global {exports} (import {module} {name}) {ty})")]
    GlobalImport {
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: GlobalType,
    },
    #[k::syntax("(global {id} {exports} (import {module} {name}) {ty})")]
    GlobalImportNamed {
        id: WasmId,
        exports: InlineExports,
        module: WasmString,
        name: WasmString,
        ty: GlobalType,
    },

    // -- Exports & Start --
    #[k::syntax("(export {name} {desc})")]
    Export { name: WasmString, desc: ExportDesc },
    #[k::syntax("(start {func})")]
    Start { func: Index },

    // -- Active element segments (MVP forms) --
    #[k::syntax("(elem {offset} {funcs})")]
    ElemActive { offset: OffsetExpr, funcs: Indices },
    #[k::syntax("(elem {id} {offset} {funcs})")]
    ElemActiveNamed {
        id: WasmId,
        offset: OffsetExpr,
        funcs: Indices,
    },
    #[k::syntax("(elem (table {table}) {offset} {funcs})")]
    ElemActiveTable {
        table: Index,
        offset: OffsetExpr,
        funcs: Indices,
    },
    #[k::syntax("(elem {id} (table {table}) {offset} {funcs})")]
    ElemActiveTableNamed {
        id: WasmId,
        table: Index,
        offset: OffsetExpr,
        funcs: Indices,
    },

    // -- Active data segments (MVP forms) --
    #[k::syntax("(data {offset} {bytes})")]
    DataActive {
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
    #[k::syntax("(data {id} {offset} {bytes})")]
    DataActiveNamed {
        id: WasmId,
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
    #[k::syntax("(data (memory {mem}) {offset} {bytes})")]
    DataActiveMem {
        mem: Index,
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
    #[k::syntax("(data {id} (memory {mem}) {offset} {bytes})")]
    DataActiveMemNamed {
        id: WasmId,
        mem: Index,
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
}

/// Core Wasm module forms (text, binary, and quote).
#[k::constructors(sort = Module, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpModule {
    #[k::syntax("(module {fields})")]
    Text { fields: ModuleFields },
    #[k::syntax("(module {id} {fields})")]
    TextNamed { id: WasmId, fields: ModuleFields },
    #[k::syntax("(module binary {bytes})")]
    Binary { bytes: WasmStrings },
    #[k::syntax("(module {id} binary {bytes})")]
    BinaryNamed { id: WasmId, bytes: WasmStrings },
    #[k::syntax("(module quote {strings})")]
    Quote { strings: WasmStrings },
    #[k::syntax("(module {id} quote {strings})")]
    QuoteNamed { id: WasmId, strings: WasmStrings },
}
