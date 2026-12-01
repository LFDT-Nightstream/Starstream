//! WebAssembly 1.0 MVP concrete WAT syntax (including `mutable-global`).
//!
//! Covers numeric value types (`i32`, `i64`, `f32`, `f64`), core module types
//! and sections (with concrete WAT abbreviations for inline imports, inline
//! exports, inline elem/data, and optional `$id` binders), structured linear
//! control flow (`block`, `loop`, `if`/`else`/`end`), and all MVP plain
//! instructions.

use crate::core::{
    BlockBody, BlockEnd, BlockInstr, BlockTail, ElsePart, ExportDesc, FuncBody, FuncContent,
    FuncInner, FuncSpec, FuncType, GlobalInner, GlobalSpec, GlobalType, IfEnd, IfTail, ImportDesc,
    InlineExports, Instrs, Limits, LoadStoreOp, Locals, MemArg, MemType, MemoryInner, MemorySpec,
    Module, ModuleField, ModuleFields, NumType, OffsetExpr, ParamsResults, PlainInstr, RefType,
    TableInner, TableSpec, TableType, TypeUse, ValType,
};
use crate::lexical::{FloatVal, Index, Indices, IntVal, NatLit, WasmId, WasmString, WasmStrings};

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
    #[k::syntax("(func)")]
    FuncEmpty(),
    #[k::syntax("(func {sig})")]
    Func { sig: ParamsResults },
}

/// Combined `<typeuse> <instr>+` body inside `block`/`loop`/`if`.
#[k::constructors(sort = BlockBody, result = k::KResult)]
#[rustfmt::skip]
pub enum BlockBodySyntax {
    #[k::syntax("{ty} {body}")]
    Typed { ty: TypeUse, body: Instrs },
}

/// Closing `end` or `end $label` of a linear structured block.
#[k::constructors(sort = BlockEnd, result = k::KResult)]
#[rustfmt::skip]
pub enum BlockEndSyntax {
    #[k::syntax("end")]
    End(),
    #[k::syntax("end {label}")]
    EndNamed { label: WasmId },
}

/// Non-empty body followed by `end [$label]` inside `block`/`loop`.
#[k::constructors(sort = BlockTail, result = k::KResult)]
#[rustfmt::skip]
pub enum BlockTailSyntax {
    #[k::syntax("{body} {end}")]
    Body { body: BlockBody, end: BlockEnd },
}

/// `else [$label] <instr>* end [$label]` tail of a linear `if`.
#[k::constructors(sort = ElsePart, result = k::KResult)]
#[rustfmt::skip]
pub enum ElsePartSyntax {
    #[k::syntax("else {end}")]
    Empty { end: BlockEnd },
    #[k::syntax("else {body} {end}")]
    Body { body: Instrs, end: BlockEnd },
    #[k::syntax("else {label} {end}")]
    NamedEmpty { label: WasmId, end: BlockEnd },
    #[k::syntax("else {label} {body} {end}")]
    NamedBody {
        label: WasmId,
        body: Instrs,
        end: BlockEnd,
    },
}

/// Non-empty `then` body followed by `IfEnd` (`end` or `else ... end`).
#[k::constructors(sort = IfTail, result = k::KResult)]
#[rustfmt::skip]
pub enum IfTailSyntax {
    #[k::syntax("{body} {end}")]
    Body { body: BlockBody, end: IfEnd },
}

/// Structured linear control instructions (`block`, `loop`, `if`/`else`/`end`).
#[k::constructors(sort = BlockInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum MvpBlockInstr {
    #[k::syntax("block {tail}")]
    Block { tail: BlockTail },
    #[k::syntax("block {label} {tail}")]
    BlockNamed { label: WasmId, tail: BlockTail },

    #[k::syntax("loop {tail}")]
    Loop { tail: BlockTail },
    #[k::syntax("loop {label} {tail}")]
    LoopNamed { label: WasmId, tail: BlockTail },

    #[k::syntax("if {tail}")]
    If { tail: IfTail },
    #[k::syntax("if {label} {tail}")]
    IfNamed { label: WasmId, tail: IfTail },
}

/// Memory load/store opcodes paired with optional `MemArg` in `MvpInstr`.
#[k::constructors(sort = LoadStoreOp, result = k::KResult)]
#[rustfmt::skip]
pub enum LoadStoreOpSyntax {
    #[k::syntax("i32.load")] I32Load(),
    #[k::syntax("i64.load")] I64Load(),
    #[k::syntax("f32.load")] F32Load(),
    #[k::syntax("f64.load")] F64Load(),
    #[k::syntax("i32.load8_s")] I32Load8S(),
    #[k::syntax("i32.load8_u")] I32Load8U(),
    #[k::syntax("i32.load16_s")] I32Load16S(),
    #[k::syntax("i32.load16_u")] I32Load16U(),
    #[k::syntax("i64.load8_s")] I64Load8S(),
    #[k::syntax("i64.load8_u")] I64Load8U(),
    #[k::syntax("i64.load16_s")] I64Load16S(),
    #[k::syntax("i64.load16_u")] I64Load16U(),
    #[k::syntax("i64.load32_s")] I64Load32S(),
    #[k::syntax("i64.load32_u")] I64Load32U(),

    #[k::syntax("i32.store")] I32Store(),
    #[k::syntax("i64.store")] I64Store(),
    #[k::syntax("f32.store")] F32Store(),
    #[k::syntax("f64.store")] F64Store(),
    #[k::syntax("i32.store8")] I32Store8(),
    #[k::syntax("i32.store16")] I32Store16(),
    #[k::syntax("i64.store8")] I64Store8(),
    #[k::syntax("i64.store16")] I64Store16(),
    #[k::syntax("i64.store32")] I64Store32(),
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
    #[k::syntax("br_table {targets}")] BrTable { targets: Indices },
    #[k::syntax("return")] Return(),
    #[k::syntax("call {func}")] Call { func: Index },
    #[k::syntax("call_indirect")] CallIndirectEmpty(),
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
    #[k::syntax("{op}")] MemOp { op: LoadStoreOp },
    #[k::syntax("{op} {memarg}")] MemOpArg { op: LoadStoreOp, memarg: MemArg },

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
    #[k::syntax("(func)")]
    FuncEmpty(),
    #[k::syntax("(func {ty})")]
    Func { ty: TypeUse },
    #[k::syntax("(func {id})")]
    FuncNamedEmpty { id: WasmId },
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

/// Explicit offset expression: `(offset <instr>+)`.
/// Folded instructions are also `OffsetExpr` via `FoldedInstr: OffsetExpr`.
#[k::constructors(sort = OffsetExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum OffsetExprSyntax {
    #[k::syntax("(offset {expr})")]
    Offset { expr: Instrs },
}

/// Telescoping function body / content / spec / inner helpers for `(func ...)`.
#[k::constructors(sort = FuncBody, result = k::KResult)]
#[rustfmt::skip]
pub enum FuncBodySyntax {
    #[k::syntax("{locals} {body}")]
    LocalsBody { locals: Locals, body: Instrs },
}

#[k::constructors(sort = FuncContent, result = k::KResult)]
#[rustfmt::skip]
pub enum FuncContentSyntax {
    #[k::syntax("{ty} {body}")]
    TypedBody { ty: TypeUse, body: FuncBody },
}

#[k::constructors(sort = FuncSpec, result = k::KResult)]
#[rustfmt::skip]
pub enum FuncSpecSyntax {
    #[k::syntax("(import {module} {name})")]
    ImportEmpty { module: WasmString, name: WasmString },
    #[k::syntax("(import {module} {name}) {ty}")]
    Import {
        module: WasmString,
        name: WasmString,
        ty: TypeUse,
    },
}

#[k::constructors(sort = FuncInner, result = k::KResult)]
#[rustfmt::skip]
pub enum FuncInnerSyntax {
    #[k::syntax("{exports} {spec}")]
    ExportsSpec {
        exports: InlineExports,
        spec: FuncSpec,
    },
}

/// Telescoping table spec / inner helpers for `(table ...)`.
#[k::constructors(sort = TableSpec, result = k::KResult)]
#[rustfmt::skip]
pub enum TableSpecSyntax {
    #[k::syntax("{ty}")]
    Defined { ty: TableType },
    #[k::syntax("(import {module} {name}) {ty}")]
    Import {
        module: WasmString,
        name: WasmString,
        ty: TableType,
    },
    #[k::syntax("{reftype} (elem)")]
    InlineElemEmpty { reftype: RefType },
    #[k::syntax("{reftype} (elem {funcs})")]
    InlineElem { reftype: RefType, funcs: Indices },
}

#[k::constructors(sort = TableInner, result = k::KResult)]
#[rustfmt::skip]
pub enum TableInnerSyntax {
    #[k::syntax("{exports} {spec}")]
    ExportsSpec {
        exports: InlineExports,
        spec: TableSpec,
    },
}

/// Telescoping memory spec / inner helpers for `(memory ...)`.
#[k::constructors(sort = MemorySpec, result = k::KResult)]
#[rustfmt::skip]
pub enum MemorySpecSyntax {
    #[k::syntax("{ty}")]
    Defined { ty: MemType },
    #[k::syntax("(import {module} {name}) {ty}")]
    Import {
        module: WasmString,
        name: WasmString,
        ty: MemType,
    },
    #[k::syntax("(data)")]
    InlineDataEmpty(),
    #[k::syntax("(data {data})")]
    InlineData { data: WasmStrings },
}

#[k::constructors(sort = MemoryInner, result = k::KResult)]
#[rustfmt::skip]
pub enum MemoryInnerSyntax {
    #[k::syntax("{exports} {spec}")]
    ExportsSpec {
        exports: InlineExports,
        spec: MemorySpec,
    },
}

/// Telescoping global spec / inner helpers for `(global ...)`.
#[k::constructors(sort = GlobalSpec, result = k::KResult)]
#[rustfmt::skip]
pub enum GlobalSpecSyntax {
    #[k::syntax("{ty} {init}")]
    Defined { ty: GlobalType, init: Instrs },
    #[k::syntax("(import {module} {name}) {ty}")]
    Import {
        module: WasmString,
        name: WasmString,
        ty: GlobalType,
    },
}

#[k::constructors(sort = GlobalInner, result = k::KResult)]
#[rustfmt::skip]
pub enum GlobalInnerSyntax {
    #[k::syntax("{exports} {spec}")]
    ExportsSpec {
        exports: InlineExports,
        spec: GlobalSpec,
    },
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
    #[k::syntax("(func)")]
    FuncEmpty(),
    #[k::syntax("(func {id})")]
    FuncNamedEmpty { id: WasmId },
    #[k::syntax("(func {inner})")]
    Func { inner: FuncInner },
    #[k::syntax("(func {id} {inner})")]
    FuncNamed { id: WasmId, inner: FuncInner },

    // -- Tables (defined, inline-imported, and inline-elem) --
    #[k::syntax("(table {inner})")]
    Table { inner: TableInner },
    #[k::syntax("(table {id} {inner})")]
    TableNamed { id: WasmId, inner: TableInner },

    // -- Memories (defined, inline-imported, and inline-data) --
    #[k::syntax("(memory {inner})")]
    Memory { inner: MemoryInner },
    #[k::syntax("(memory {id} {inner})")]
    MemoryNamed { id: WasmId, inner: MemoryInner },

    // -- Globals (defined and inline-imported) --
    #[k::syntax("(global {inner})")]
    Global { inner: GlobalInner },
    #[k::syntax("(global {id} {inner})")]
    GlobalNamed { id: WasmId, inner: GlobalInner },

    // -- Exports & Start --
    #[k::syntax("(export {name} {desc})")]
    Export { name: WasmString, desc: ExportDesc },
    #[k::syntax("(start {func})")]
    Start { func: Index },

    // -- Active element segments (MVP forms) --
    #[k::syntax("(elem {offset})")]
    ElemActiveEmpty { offset: OffsetExpr },
    #[k::syntax("(elem {offset} {funcs})")]
    ElemActive { offset: OffsetExpr, funcs: Indices },
    #[k::syntax("(elem {id} {offset})")]
    ElemActiveNamedEmpty { id: WasmId, offset: OffsetExpr },
    #[k::syntax("(elem {id} {offset} {funcs})")]
    ElemActiveNamed {
        id: WasmId,
        offset: OffsetExpr,
        funcs: Indices,
    },
    #[k::syntax("(elem (table {table}) {offset})")]
    ElemActiveTableEmpty { table: Index, offset: OffsetExpr },
    #[k::syntax("(elem (table {table}) {offset} {funcs})")]
    ElemActiveTable {
        table: Index,
        offset: OffsetExpr,
        funcs: Indices,
    },
    #[k::syntax("(elem {id} (table {table}) {offset})")]
    ElemActiveTableNamedEmpty {
        id: WasmId,
        table: Index,
        offset: OffsetExpr,
    },
    #[k::syntax("(elem {id} (table {table}) {offset} {funcs})")]
    ElemActiveTableNamed {
        id: WasmId,
        table: Index,
        offset: OffsetExpr,
        funcs: Indices,
    },

    // -- Active data segments (MVP forms) --
    #[k::syntax("(data {offset})")]
    DataActiveEmpty { offset: OffsetExpr },
    #[k::syntax("(data {offset} {bytes})")]
    DataActive {
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
    #[k::syntax("(data {id} {offset})")]
    DataActiveNamedEmpty { id: WasmId, offset: OffsetExpr },
    #[k::syntax("(data {id} {offset} {bytes})")]
    DataActiveNamed {
        id: WasmId,
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
    #[k::syntax("(data (memory {mem}) {offset})")]
    DataActiveMemEmpty { mem: Index, offset: OffsetExpr },
    #[k::syntax("(data (memory {mem}) {offset} {bytes})")]
    DataActiveMem {
        mem: Index,
        offset: OffsetExpr,
        bytes: WasmStrings,
    },
    #[k::syntax("(data {id} (memory {mem}) {offset})")]
    DataActiveMemNamedEmpty {
        id: WasmId,
        mem: Index,
        offset: OffsetExpr,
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
    #[k::syntax("(module)")]
    Empty(),
    #[k::syntax("(module {id})")]
    EmptyNamed { id: WasmId },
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
