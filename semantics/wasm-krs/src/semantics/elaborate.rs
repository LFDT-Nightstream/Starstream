//! Elaboration of concrete WAT (`Module`, `FoldedInstr`, `$id` binders, inline
//! imports/exports/elem/data/type-uses) into normalized, indexed Core Wasm IR.

use k::Term;
use k::builtin::{Bool, Bytes, Int, Map, bytes, int, map, string};

use crate::core::bulk_memory::{
    BulkElemItem, BulkElemList, BulkMemoryInstr, BulkMemoryModuleField,
};
use crate::core::folded::{
    FoldedElseSyntax, FoldedIfPrefixSyntax, FoldedIfTailSyntax, FoldedSyntax, FoldedThenSyntax,
};
use crate::core::multi_value::MultiValueTypeUse;
use crate::core::mvp::{
    BlockBodySyntax, BlockTailSyntax, ElsePartSyntax, FuncBodySyntax, FuncContentSyntax,
    FuncInnerSyntax, FuncSpecSyntax, FuncTypeSyntax, GlobalInnerSyntax, GlobalSpecSyntax,
    GlobalTypeSyntax, IfTailSyntax, LimitsSyntax, LoadStoreOpSyntax, MemoryInnerSyntax,
    MemorySpecSyntax, MvpBlockInstr, MvpExportDesc, MvpImportDesc, MvpInstr, MvpModule,
    MvpModuleField, NumTypeSyntax, OffsetExprSyntax, TableInnerSyntax, TableSpecSyntax,
    TableTypeSyntax,
};
use crate::core::reference_types::{RefTypesHeapType, RefTypesRefType, ReferenceTypesInstr};
use crate::core::sign_extension::SignExtensionInstr;
use crate::core::tail_call::TailCallInstr;
use crate::core::{
    BlockBody, BlockTail, ElemItem, ElemItems, ElemItemsSeq, ElemList, ExportDesc, FoldedElse,
    FoldedIfPrefix, FoldedIfTail, FoldedInstr, FoldedInstrs, FoldedInstrsSeq, FoldedThen, FuncBody,
    FuncContent, FuncInner, FuncSpec, FuncType, GlobalInner, GlobalSpec, GlobalType, IfEnd, IfTail,
    ImportDesc, InlineExportSyntax, InlineExports, InlineExportsSeq, Instr, Instrs, InstrsSeq,
    Limits, LoadStoreOp, LocalDecl, LocalDeclSyntax, Locals, LocalsSeq, MemArg, MemArgAttrSyntax,
    MemArgSeq, MemType, MemoryInner, MemorySpec, Module, ModuleField, ModuleFields,
    ModuleFieldsSeq, OffsetExpr, ParamDecl, ParamDeclSyntax, Params, ParamsResults,
    ParamsResultsSyntax, ParamsSeq, PlainInstr, RefType, ResultDeclSyntax, Results, ResultsSeq,
    TableInner, TableSpec, TableType, TypeUse, ValType, ValTypes, ValTypesSeq,
};
use crate::lexical::{Index, Indices, IndicesSeq, NatLit, WasmId, WasmString};
use crate::semantics::tokens::{DecodeIntVal, DecodeNat, DecodeWasmString, IdToString};
use crate::semantics::{
    DecodeWasmStringsBytes, IntList, IntListCtor, PAGE_SIZE, StrList, StrListCtor,
};

// ---------------------------------------------------------------------------
// Normalized Core Wasm IR sorts & constructors (all `internal`)
// ---------------------------------------------------------------------------

k::sorts! {
    NormValType: k::KResult;
    NormValTypeList: k::KResult;
    NormFuncType: k::KResult;
    IntUnOp: k::KResult;
    IntBinOp: k::KResult;
    MemLoadKind: k::KResult;
    MemStoreKind: k::KResult;
    NormInstr: k::KResult;
    NormInstrs: k::KResult;
    NormInstrList: k::KResult;
    NormImport: k::KResult;
    NormImportList: k::KResult;
    NormFunc: k::KResult;
    NormFuncList: k::KResult;
    NormTable: k::KResult;
    NormTableList: k::KResult;
    NormMem: k::KResult;
    NormMemList: k::KResult;
    NormGlobal: k::KResult;
    NormGlobalList: k::KResult;
    NormExport: k::KResult;
    NormExportList: k::KResult;
    NormElem: k::KResult;
    NormElemList: k::KResult;
    NormData: k::KResult;
    NormDataList: k::KResult;
    NormModule: k::KResult;

    // Elaboration-time index environments & accumulators.
    ModEnv: k::KResult;
    LocalEnv: k::KResult;
    TypeUseInfo: k::KResult;
    LimitsRec: k::KResult;
    MemArgInfo: k::KResult;
    OptLabel: k::KResult;
}

#[k::constructors(sort = NormValType, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormValTypeCtor {
    #[k::syntax("#nI32")] NI32(),
    #[k::syntax("#nI64")] NI64(),
    #[k::syntax("#nF32")] NF32(),
    #[k::syntax("#nF64")] NF64(),
    #[k::syntax("#nFuncRef")] NFuncRef(),
    #[k::syntax("#nExternRef")] NExternRef(),
}

#[k::constructors(sort = NormValTypeList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormValTypeListCtor {
    #[k::syntax(".NormValTypeList")] Nil(),
    #[k::syntax("#nvtCons({head}, {tail})")] Cons { head: NormValType, tail: NormValTypeList },
}

#[k::constructors(sort = NormFuncType, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormFuncTypeCtor {
    #[k::syntax("#nFuncTy({params}, {results})")]
    FuncType {
        params: NormValTypeList,
        results: NormValTypeList,
    },
}

#[k::constructors(sort = IntUnOp, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum IntUnOpCtor {
    #[k::syntax("#uEqz")] Eqz(),
    #[k::syntax("#uClz")] Clz(),
    #[k::syntax("#uCtz")] Ctz(),
    #[k::syntax("#uPopcnt")] Popcnt(),
    #[k::syntax("#uExt8S")] Extend8S(),
    #[k::syntax("#uExt16S")] Extend16S(),
    #[k::syntax("#uExt32S")] Extend32S(),
}

#[k::constructors(sort = IntBinOp, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum IntBinOpCtor {
    #[k::syntax("#bEq")] Eq(),
    #[k::syntax("#bNe")] Ne(),
    #[k::syntax("#bLtS")] LtS(),
    #[k::syntax("#bLtU")] LtU(),
    #[k::syntax("#bGtS")] GtS(),
    #[k::syntax("#bGtU")] GtU(),
    #[k::syntax("#bLeS")] LeS(),
    #[k::syntax("#bLeU")] LeU(),
    #[k::syntax("#bGeS")] GeS(),
    #[k::syntax("#bGeU")] GeU(),
    #[k::syntax("#bAdd")] Add(),
    #[k::syntax("#bSub")] Sub(),
    #[k::syntax("#bMul")] Mul(),
    #[k::syntax("#bDivS")] DivS(),
    #[k::syntax("#bDivU")] DivU(),
    #[k::syntax("#bRemS")] RemS(),
    #[k::syntax("#bRemU")] RemU(),
    #[k::syntax("#bAnd")] And(),
    #[k::syntax("#bOr")] Or(),
    #[k::syntax("#bXor")] Xor(),
    #[k::syntax("#bShl")] Shl(),
    #[k::syntax("#bShrS")] ShrS(),
    #[k::syntax("#bShrU")] ShrU(),
    #[k::syntax("#bRotl")] Rotl(),
    #[k::syntax("#bRotr")] Rotr(),
}

#[k::constructors(sort = MemLoadKind, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum MemLoadKindCtor {
    #[k::syntax("#ldI32")] I32(),
    #[k::syntax("#ldI64")] I64(),
    #[k::syntax("#ldI32_8S")] I32_8S(),
    #[k::syntax("#ldI32_8U")] I32_8U(),
    #[k::syntax("#ldI32_16S")] I32_16S(),
    #[k::syntax("#ldI32_16U")] I32_16U(),
    #[k::syntax("#ldI64_8S")] I64_8S(),
    #[k::syntax("#ldI64_8U")] I64_8U(),
    #[k::syntax("#ldI64_16S")] I64_16S(),
    #[k::syntax("#ldI64_16U")] I64_16U(),
    #[k::syntax("#ldI64_32S")] I64_32S(),
    #[k::syntax("#ldI64_32U")] I64_32U(),
    #[k::syntax("#ldFloat")] FloatUnsupported(),
}

#[k::constructors(sort = MemStoreKind, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum MemStoreKindCtor {
    #[k::syntax("#stI32")] I32(),
    #[k::syntax("#stI64")] I64(),
    #[k::syntax("#stI32_8")] I32_8(),
    #[k::syntax("#stI32_16")] I32_16(),
    #[k::syntax("#stI64_8")] I64_8(),
    #[k::syntax("#stI64_16")] I64_16(),
    #[k::syntax("#stI64_32")] I64_32(),
    #[k::syntax("#stFloat")] FloatUnsupported(),
}

#[k::constructors(sort = NormInstr, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormInstrCtor {
    #[k::syntax("#niUnreachable")] NUnreachable(),
    #[k::syntax("#niNop")] NNop(),
    #[k::syntax("#niBlock({p}, {r}, {body})")] NBlock { p: Int, r: Int, body: NormInstrs },
    #[k::syntax("#niLoop({p}, {r}, {body})")] NLoop { p: Int, r: Int, body: NormInstrs },
    #[k::syntax("#niIf({p}, {r}, {t}, {e})")] NIf { p: Int, r: Int, t: NormInstrs, e: NormInstrs },
    #[k::syntax("#niBr({depth})")] NBr { depth: Int },
    #[k::syntax("#niBrIf({depth})")] NBrIf { depth: Int },
    #[k::syntax("#niBrTable({targets}, {default})")] NBrTable { targets: IntList, default: Int },
    #[k::syntax("#niReturn")] NReturn(),
    #[k::syntax("#niCall({func})")] NCall { func: Int },
    #[k::syntax("#niCallIndirect({table}, {ty})")] NCallIndirect { table: Int, ty: NormFuncType },
    #[k::syntax("#niReturnCall({func})")] NReturnCall { func: Int },
    #[k::syntax("#niReturnCallIndirect({table}, {ty})")] NReturnCallIndirect { table: Int, ty: NormFuncType },

    #[k::syntax("#niDrop")] NDrop(),
    #[k::syntax("#niSelect")] NSelect(),

    #[k::syntax("#niLocalGet({idx})")] NLocalGet { idx: Int },
    #[k::syntax("#niLocalSet({idx})")] NLocalSet { idx: Int },
    #[k::syntax("#niLocalTee({idx})")] NLocalTee { idx: Int },
    #[k::syntax("#niGlobalGet({idx})")] NGlobalGet { idx: Int },
    #[k::syntax("#niGlobalSet({idx})")] NGlobalSet { idx: Int },

    #[k::syntax("#niRefNullFunc")] NRefNullFunc(),
    #[k::syntax("#niRefNullExtern")] NRefNullExtern(),
    #[k::syntax("#niRefIsNull")] NRefIsNull(),
    #[k::syntax("#niRefFunc({func})")] NRefFunc { func: Int },
    #[k::syntax("#niTableGet({table})")] NTableGet { table: Int },
    #[k::syntax("#niTableSet({table})")] NTableSet { table: Int },
    #[k::syntax("#niTableSize({table})")] NTableSize { table: Int },
    #[k::syntax("#niTableGrow({table})")] NTableGrow { table: Int },
    #[k::syntax("#niTableFill({table})")] NTableFill { table: Int },
    #[k::syntax("#niTableInit({table}, {elem})")] NTableInit { table: Int, elem: Int },
    #[k::syntax("#niElemDrop({elem})")] NElemDrop { elem: Int },
    #[k::syntax("#niTableCopy({dst}, {src})")] NTableCopy { dst: Int, src: Int },

    #[k::syntax("#niLoad({kind}, {offset})")] NLoad { kind: MemLoadKind, offset: Int },
    #[k::syntax("#niStore({kind}, {offset})")] NStore { kind: MemStoreKind, offset: Int },
    #[k::syntax("#niMemSize")] NMemSize(),
    #[k::syntax("#niMemGrow")] NMemGrow(),
    #[k::syntax("#niMemInit({data})")] NMemInit { data: Int },
    #[k::syntax("#niDataDrop({data})")] NDataDrop { data: Int },
    #[k::syntax("#niMemCopy")] NMemCopy(),
    #[k::syntax("#niMemFill")] NMemFill(),

    #[k::syntax("#niI32Const({v})")] NI32Const { v: Int },
    #[k::syntax("#niI64Const({v})")] NI64Const { v: Int },
    #[k::syntax("#niI32Un({op})")] NI32Un { op: IntUnOp },
    #[k::syntax("#niI32Bin({op})")] NI32Bin { op: IntBinOp },
    #[k::syntax("#niI64Un({op})")] NI64Un { op: IntUnOp },
    #[k::syntax("#niI64Bin({op})")] NI64Bin { op: IntBinOp },
    #[k::syntax("#niI32WrapI64")] NI32WrapI64(),
    #[k::syntax("#niI64ExtendI32S")] NI64ExtendI32S(),
    #[k::syntax("#niI64ExtendI32U")] NI64ExtendI32U(),
    #[k::syntax("#niFloatUnsupported")] NFloatUnsupported(),
}

#[k::constructors(sort = NormInstrs, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormInstrsCtor {
    #[k::syntax(".NormInstrs")] Nil(),
    #[k::syntax("#nisCons({head}, {tail})")] Cons { head: NormInstr, tail: NormInstrs },
}

#[k::constructors(sort = NormInstrList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormInstrListCtor {
    #[k::syntax(".NormInstrList")] Nil(),
    #[k::syntax("#nilCons({head}, {tail})")] Cons { head: NormInstrs, tail: NormInstrList },
}

#[k::constructors(sort = NormImport, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormImportCtor {
    #[k::syntax("#nImpFunc({module}, {name}, {ty})")]
    Func { module: string::String, name: string::String, ty: Int },
    #[k::syntax("#nImpTable({module}, {name}, {min}, {max}, {reftype})")]
    Table { module: string::String, name: string::String, min: Int, max: Int, reftype: NormValType },
    #[k::syntax("#nImpMem({module}, {name}, {min}, {max})")]
    Mem { module: string::String, name: string::String, min: Int, max: Int },
    #[k::syntax("#nImpGlobal({module}, {name}, {mutable}, {ty})")]
    Global { module: string::String, name: string::String, mutable: Bool, ty: NormValType },
}

#[k::constructors(sort = NormImportList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormImportListCtor {
    #[k::syntax(".NormImportList")] Nil(),
    #[k::syntax("#nimpCons({head}, {tail})")] Cons { head: NormImport, tail: NormImportList },
}

#[k::constructors(sort = NormFunc, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormFuncCtor {
    #[k::syntax("#nFunc({ty}, {locals}, {body})")]
    Func {
        ty: Int,
        locals: NormValTypeList,
        body: NormInstrs,
    },
}

#[k::constructors(sort = NormFuncList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormFuncListCtor {
    #[k::syntax(".NormFuncList")] Nil(),
    #[k::syntax("#nfnCons({head}, {tail})")] Cons { head: NormFunc, tail: NormFuncList },
}

#[k::constructors(sort = NormTable, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormTableCtor {
    #[k::syntax("#nTable({min}, {max}, {reftype})")]
    Table { min: Int, max: Int, reftype: NormValType },
}

#[k::constructors(sort = NormTableList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormTableListCtor {
    #[k::syntax(".NormTableList")] Nil(),
    #[k::syntax("#ntblCons({head}, {tail})")] Cons { head: NormTable, tail: NormTableList },
}

#[k::constructors(sort = NormMem, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormMemCtor {
    #[k::syntax("#nMem({min}, {max})")] Mem { min: Int, max: Int },
}

#[k::constructors(sort = NormMemList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormMemListCtor {
    #[k::syntax(".NormMemList")] Nil(),
    #[k::syntax("#nmemCons({head}, {tail})")] Cons { head: NormMem, tail: NormMemList },
}

#[k::constructors(sort = NormGlobal, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormGlobalCtor {
    #[k::syntax("#nGlobal({mutable}, {ty}, {init})")]
    Global {
        mutable: Bool,
        ty: NormValType,
        init: NormInstrs,
    },
}

#[k::constructors(sort = NormGlobalList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormGlobalListCtor {
    #[k::syntax(".NormGlobalList")] Nil(),
    #[k::syntax("#nglbCons({head}, {tail})")] Cons { head: NormGlobal, tail: NormGlobalList },
}

#[k::constructors(sort = NormExport, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormExportCtor {
    /// `kind`: `0 = func`, `1 = table`, `2 = mem`, `3 = global`.
    #[k::syntax("#nExport({name}, {kind}, {idx})")]
    Export { name: string::String, kind: Int, idx: Int },
}

#[k::constructors(sort = NormExportList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormExportListCtor {
    #[k::syntax(".NormExportList")] Nil(),
    #[k::syntax("#nexpCons({head}, {tail})")] Cons { head: NormExport, tail: NormExportList },
}

#[k::constructors(sort = NormElem, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormElemCtor {
    #[k::syntax("#nElemPassive({items})")] Passive { items: NormInstrList },
    #[k::syntax("#nElemDeclarative")] Declarative(),
    #[k::syntax("#nElemActive({table}, {offset}, {items})")]
    Active {
        table: Int,
        offset: NormInstrs,
        items: NormInstrList,
    },
}

#[k::constructors(sort = NormElemList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormElemListCtor {
    #[k::syntax(".NormElemList")] Nil(),
    #[k::syntax("#nelmCons({head}, {tail})")] Cons { head: NormElem, tail: NormElemList },
}

#[k::constructors(sort = NormData, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormDataCtor {
    #[k::syntax("#nDataPassive({data})")] Passive { data: Bytes },
    #[k::syntax("#nDataActive({mem}, {offset}, {data})")]
    Active { mem: Int, offset: NormInstrs, data: Bytes },
}

#[k::constructors(sort = NormDataList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NormDataListCtor {
    #[k::syntax(".NormDataList")] Nil(),
    #[k::syntax("#ndatCons({head}, {tail})")] Cons { head: NormData, tail: NormDataList },
}

#[k::constructors(sort = NormModule, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NormModuleCtor {
    #[k::syntax("#nModule({name}, {types}, {imports}, {funcs}, {tables}, {mems}, {globals}, {exports}, {start}, {elems}, {datas})")]
    Module {
        name: string::String,
        types: Map<Int, NormFuncType>,
        imports: NormImportList,
        funcs: NormFuncList,
        tables: NormTableList,
        mems: NormMemList,
        globals: NormGlobalList,
        exports: NormExportList,
        start: Int,
        elems: NormElemList,
        datas: NormDataList,
    },
}

// ---------------------------------------------------------------------------
// Elaboration helpers (environments, small records)
// ---------------------------------------------------------------------------

#[k::constructors(sort = ModEnv, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ModEnvCtor {
    #[k::syntax("#modEnv({types}, {type_ids}, {n_types}, {func_ids}, {n_funcs}, {table_ids}, {n_tables}, {mem_ids}, {n_mems}, {global_ids}, {n_globals}, {elem_ids}, {n_elems}, {data_ids}, {n_datas})")]
    Env {
        types: Map<Int, NormFuncType>,
        type_ids: Map<string::String, Int>,
        n_types: Int,
        func_ids: Map<string::String, Int>,
        n_funcs: Int,
        table_ids: Map<string::String, Int>,
        n_tables: Int,
        mem_ids: Map<string::String, Int>,
        n_mems: Int,
        global_ids: Map<string::String, Int>,
        n_globals: Int,
        elem_ids: Map<string::String, Int>,
        n_elems: Int,
        data_ids: Map<string::String, Int>,
        n_datas: Int,
    },
}

#[k::constructors(sort = LocalEnv, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum LocalEnvCtor {
    #[k::syntax("#localEnv({ids}, {count}, {tys})")]
    Env {
        ids: Map<string::String, Int>,
        count: Int,
        tys: NormValTypeList,
    },
}

#[k::constructors(sort = TypeUseInfo, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum TypeUseInfoCtor {
    /// `type_idx == -1` when inline-only (no explicit `(type ...)`).
    #[k::syntax("#tyUseInfo({type_idx}, {params}, {param_ids}, {results})")]
    Info {
        type_idx: Int,
        params: NormValTypeList,
        param_ids: Map<string::String, Int>,
        results: NormValTypeList,
    },
}

#[k::constructors(sort = LimitsRec, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum LimitsRecCtor {
    #[k::syntax("#limitsRec({min}, {max})")] Limits { min: Int, max: Int },
}

#[k::constructors(sort = MemArgInfo, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum MemArgInfoCtor {
    #[k::syntax("#memArgInfo({offset}, {align})")] Info { offset: Int, align: Int },
}

#[k::constructors(sort = OptLabel, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum OptLabelCtor {
    #[k::syntax("#noLabel")] None(),
    #[k::syntax("#someLabel({name})")] Some { name: string::String },
}

// ---------------------------------------------------------------------------
// List helpers & index resolution
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn AppendNormValTypes(
    a: Term<NormValTypeList>,
    b: Term<NormValTypeList>,
) -> Term<NormValTypeList>;

k::equations! {
    for AppendNormValTypes;
    use NormValTypeListCtor::*;
    app_nvt_nil:  (Nil(), b) => b;
    app_nvt_cons: (Cons(h, t), b) => Cons(h, AppendNormValTypes(t, b));
}

#[k::function(total, internal)]
pub fn NormValTypeListLen(xs: Term<NormValTypeList>) -> Term<Int>;

k::equations! {
    for NormValTypeListLen;
    use NormValTypeListCtor::*;
    nvt_len_nil:  Nil() => 0;
    nvt_len_cons: Cons(_, t) => 1 + NormValTypeListLen(t);
}

#[k::function(total, internal)]
pub fn AppendNormInstrs(a: Term<NormInstrs>, b: Term<NormInstrs>) -> Term<NormInstrs>;

k::equations! {
    for AppendNormInstrs;
    use NormInstrsCtor::*;
    app_ni_nil:  (Nil(), b) => b;
    app_ni_cons: (Cons(h, t), b) => Cons(h, AppendNormInstrs(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormImports(a: Term<NormImportList>, b: Term<NormImportList>) -> Term<NormImportList>;

k::equations! {
    for AppendNormImports;
    use NormImportListCtor::*;
    app_nimp_nil:  (Nil(), b) => b;
    app_nimp_cons: (Cons(h, t), b) => Cons(h, AppendNormImports(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormFuncs(a: Term<NormFuncList>, b: Term<NormFuncList>) -> Term<NormFuncList>;

k::equations! {
    for AppendNormFuncs;
    use NormFuncListCtor::*;
    app_nfn_nil:  (Nil(), b) => b;
    app_nfn_cons: (Cons(h, t), b) => Cons(h, AppendNormFuncs(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormTables(a: Term<NormTableList>, b: Term<NormTableList>) -> Term<NormTableList>;

k::equations! {
    for AppendNormTables;
    use NormTableListCtor::*;
    app_ntbl_nil:  (Nil(), b) => b;
    app_ntbl_cons: (Cons(h, t), b) => Cons(h, AppendNormTables(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormMems(a: Term<NormMemList>, b: Term<NormMemList>) -> Term<NormMemList>;

k::equations! {
    for AppendNormMems;
    use NormMemListCtor::*;
    app_nmem_nil:  (Nil(), b) => b;
    app_nmem_cons: (Cons(h, t), b) => Cons(h, AppendNormMems(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormGlobals(a: Term<NormGlobalList>, b: Term<NormGlobalList>) -> Term<NormGlobalList>;

k::equations! {
    for AppendNormGlobals;
    use NormGlobalListCtor::*;
    app_nglb_nil:  (Nil(), b) => b;
    app_nglb_cons: (Cons(h, t), b) => Cons(h, AppendNormGlobals(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormExports(a: Term<NormExportList>, b: Term<NormExportList>) -> Term<NormExportList>;

k::equations! {
    for AppendNormExports;
    use NormExportListCtor::*;
    app_nexp_nil:  (Nil(), b) => b;
    app_nexp_cons: (Cons(h, t), b) => Cons(h, AppendNormExports(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormElems(a: Term<NormElemList>, b: Term<NormElemList>) -> Term<NormElemList>;

k::equations! {
    for AppendNormElems;
    use NormElemListCtor::*;
    app_nelm_nil:  (Nil(), b) => b;
    app_nelm_cons: (Cons(h, t), b) => Cons(h, AppendNormElems(t, b));
}

#[k::function(total, internal)]
pub fn AppendNormDatas(a: Term<NormDataList>, b: Term<NormDataList>) -> Term<NormDataList>;

k::equations! {
    for AppendNormDatas;
    use NormDataListCtor::*;
    app_ndat_nil:  (Nil(), b) => b;
    app_ndat_cons: (Cons(h, t), b) => Cons(h, AppendNormDatas(t, b));
}

#[k::function(total, internal)]
pub fn NormInstrListLen(xs: Term<NormInstrList>) -> Term<Int>;

k::equations! {
    for NormInstrListLen;
    use NormInstrListCtor::*;
    nil_len_nil:  Nil() => 0;
    nil_len_cons: Cons(_, t) => 1 + NormInstrListLen(t);
}

#[k::function(total, internal)]
pub fn LookupIdMap(name: Term<string::String>, m: Term<Map<string::String, Int>>) -> Term<Int>;

k::equations! {
    for LookupIdMap;

    #[k::requires(map::in_keys(name, m) && k::is!(Int, map::get(m, name)))]
    lookup_id_found: (name, m) => map::get(m, name);

    #[k::equation(owise)]
    lookup_id_missing: (_, _) => 0;
}

/// Resolve a WAT `Index` (`NatLit` or `WasmId`) using an `$id -> Int` environment map.
#[k::function(total, internal)]
pub fn ResolveIndex(idx: Term<Index>, env: Term<Map<string::String, Int>>) -> Term<Int>;

#[k::equation]
fn res_idx_nat(
    n: Term<NatLit>,
    env: Term<Map>,
    k::term![ResolveIndex(n, env)]: Term<Int>,
) -> Term<Int> {
    DecodeNat(n)
}

#[k::equation]
fn res_idx_id(
    id: Term<WasmId>,
    env: Term<Map>,
    k::term![ResolveIndex(id, env)]: Term<Int>,
) -> Term<Int> {
    LookupIdMap(IdToString(id), env)
}

/// Resolve a branch label `Index` against the lexical label stack (head = depth 0).
#[k::function(total, internal)]
pub fn ResolveLabel(idx: Term<Index>, labels: Term<StrList>) -> Term<Int>;

#[k::equation]
fn res_lbl_nat(
    n: Term<NatLit>,
    labels: Term<StrList>,
    k::term![ResolveLabel(n, labels)]: Term<Int>,
) -> Term<Int> {
    DecodeNat(n)
}

#[k::equation]
fn res_lbl_id(
    id: Term<WasmId>,
    labels: Term<StrList>,
    k::term![ResolveLabel(id, labels)]: Term<Int>,
) -> Term<Int> {
    FindLabelDepth(IdToString(id), labels, 0)
}

#[k::function(total, internal)]
pub fn FindLabelDepth(
    name: Term<string::String>,
    labels: Term<StrList>,
    depth: Term<Int>,
) -> Term<Int>;

k::equations! {
    for FindLabelDepth;
    use StrListCtor::*;

    find_lbl_nil: (_, Nil(), depth) => depth;

    #[k::requires(h == name)]
    find_lbl_hit: (name, Cons(h, _), depth) => depth;

    #[k::equation(owise)]
    find_lbl_next: (name, Cons(_, t), depth) => FindLabelDepth(name, t, depth + 1);
}

#[k::function(total, internal)]
pub fn PushOptLabel(lbl: Term<OptLabel>, labels: Term<StrList>) -> Term<StrList>;

k::equations! {
    for PushOptLabel;
    push_lbl_none: (OptLabelCtor::None(), ls) => StrListCtor::Cons("", ls);
    push_lbl_some: (OptLabelCtor::Some(name), ls) => StrListCtor::Cons(name, ls);
}

// ---------------------------------------------------------------------------
// Decoding ValType, Limits, GlobalType, MemArg, TypeUse
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn DecodeValType(ty: Term<ValType>) -> Term<NormValType>;

k::equations! {
    for DecodeValType;
    use NormValTypeCtor::*;
    use NumTypeSyntax::*;
    use RefTypesRefType::*;

    dvt_i32: I32() => NI32();
    dvt_i64: I64() => NI64();
    dvt_f32: F32() => NF32();
    dvt_f64: F64() => NF64();
    dvt_funcref: FuncRef() => NFuncRef();
    dvt_externref: ExternRef() => NExternRef();
}

#[k::function(total, internal)]
pub fn DecodeValTypes(tys: Term<ValTypes>) -> Term<NormValTypeList>;

k::equations! {
    for DecodeValTypes;

    dvts_cons: ValTypesSeq::Cons(h, t) => NormValTypeListCtor::Cons(DecodeValType(h), DecodeValTypes(t));
    #[k::requires(k::is!(ValType, ty))]
    dvts_one: ty => NormValTypeListCtor::Cons(DecodeValType(ty), NormValTypeListCtor::Nil());
    #[k::equation(owise)]
    dvts_other: _ => NormValTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn DecodeLimits(lim: Term<Limits>) -> Term<LimitsRec>;

k::equations! {
    for DecodeLimits;
    use LimitsSyntax::*;

    dlim_min: Min(lo) => LimitsRecCtor::Limits(DecodeNat(lo), -1);
    dlim_minmax: MinMax(lo, hi) => LimitsRecCtor::Limits(DecodeNat(lo), DecodeNat(hi));
}

#[k::function(total, internal)]
pub fn DecodeMemLimits(mt: Term<MemType>) -> Term<LimitsRec>;

k::equations! {
    for DecodeMemLimits;
    dml_min: LimitsSyntax::Min(lo) => LimitsRecCtor::Limits(DecodeNat(lo), -1);
    dml_minmax: LimitsSyntax::MinMax(lo, hi) => LimitsRecCtor::Limits(DecodeNat(lo), DecodeNat(hi));
}

#[k::function(total, internal)]
pub fn DecodeRefType(rt: Term<RefType>) -> Term<NormValType>;

k::equations! {
    for DecodeRefType;
    use NormValTypeCtor::*;
    use RefTypesRefType::*;

    drt_funcref: FuncRef() => NFuncRef();
    drt_externref: ExternRef() => NExternRef();
}

#[k::function(total, internal)]
pub fn DecodeTableLimits(tt: Term<TableType>) -> Term<LimitsRec>;

k::equations! {
    for DecodeTableLimits;
    dtl_tbl: TableTypeSyntax::Table(l, _) => DecodeLimits(l);
}

#[k::function(total, internal)]
pub fn DecodeTableRefType(tt: Term<TableType>) -> Term<NormValType>;

k::equations! {
    for DecodeTableRefType;
    dtrt_tbl: TableTypeSyntax::Table(_, rt) => DecodeRefType(rt);
}

#[k::function(total, internal)]
pub fn IsGlobalMutable(gt: Term<GlobalType>) -> Term<Bool>;

k::equations! {
    for IsGlobalMutable;
    igm_mut: GlobalTypeSyntax::Mut(_) => true;
    #[k::equation(owise)]
    igm_const: _ => false;
}

#[k::function(total, internal)]
pub fn GlobalValType(gt: Term<GlobalType>) -> Term<NormValType>;

k::equations! {
    for GlobalValType;
    gvt_mut: GlobalTypeSyntax::Mut(ty) => DecodeValType(ty);
    #[k::requires(k::is!(ValType, ty))]
    gvt_const: ty => DecodeValType(ty);
    #[k::equation(owise)]
    gvt_other: _ => NormValTypeCtor::NI32();
}

#[k::function(total, internal)]
pub fn DecodeMemArg(ma: Term<MemArg>, off: Term<Int>, align: Term<Int>) -> Term<MemArgInfo>;

k::equations! {
    for DecodeMemArg;
    use MemArgAttrSyntax::*;

    dma_cons_off: (MemArgSeq::Cons(Offset(n), t), _, al) => DecodeMemArg(t, DecodeNat(n), al);
    dma_cons_al:  (MemArgSeq::Cons(Align(n), t), off, _) => DecodeMemArg(t, off, DecodeNat(n));
    dma_one_off:  (Offset(n), _, al) => MemArgInfoCtor::Info(DecodeNat(n), al);
    dma_one_al:   (Align(n), off, _) => MemArgInfoCtor::Info(off, DecodeNat(n));
}

#[k::function(total, internal)]
pub fn MemArgOffset(info: Term<MemArgInfo>) -> Term<Int>;

k::equations! {
    for MemArgOffset;
    mao_get: MemArgInfoCtor::Info(off, _) => off;
}

// ---------------------------------------------------------------------------
// Params / Results / Locals / FuncType / TypeUse decoding
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn CollectParams(ps: Term<Params>, env: Term<LocalEnv>) -> Term<LocalEnv>;

k::equations! {
    for CollectParams;

    cp_cons: (ParamsSeq::Cons(h, t), env) => CollectParams(t, CollectOneParam(h, env));
    #[k::requires(k::is!(ParamDecl, p))]
    cp_one: (p, env) => CollectOneParam(p, env);
    #[k::equation(owise)]
    cp_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn CollectOneParam(p: Term<ParamDecl>, env: Term<LocalEnv>) -> Term<LocalEnv>;

k::equations! {
    for CollectOneParam;
    use LocalEnvCtor::*;
    use ParamDeclSyntax::*;

    cop_empty: (Empty(), env) => env;
    cop_named: (Named(id, ty), Env(ids, count, tys)) =>
        Env(
            map::update(ids, IdToString(id), count),
            count + 1,
            AppendNormValTypes(tys, NormValTypeListCtor::Cons(DecodeValType(ty), NormValTypeListCtor::Nil())),
        );
    cop_anon: (Anon(vtys), Env(ids, count, tys)) =>
        Env(
            ids,
            count + NormValTypeListLen(DecodeValTypes(vtys)),
            AppendNormValTypes(tys, DecodeValTypes(vtys)),
        );
}

#[k::function(total, internal)]
pub fn CollectResults(rs: Term<Results>) -> Term<NormValTypeList>;

k::equations! {
    for CollectResults;
    use ResultDeclSyntax::*;

    cr_cons_empty: ResultsSeq::Cons(Empty(), t) => CollectResults(t);
    cr_cons: ResultsSeq::Cons(Result(vtys), t) =>
        AppendNormValTypes(DecodeValTypes(vtys), CollectResults(t));
    cr_one_empty: Empty() => NormValTypeListCtor::Nil();
    cr_one: Result(vtys) => DecodeValTypes(vtys);
}

#[k::function(total, internal)]
pub fn CollectLocals(ls: Term<Locals>, env: Term<LocalEnv>) -> Term<LocalEnv>;

k::equations! {
    for CollectLocals;

    cl_cons: (LocalsSeq::Cons(h, t), env) => CollectLocals(t, CollectOneLocal(h, env));
    #[k::requires(k::is!(LocalDecl, l))]
    cl_one: (l, env) => CollectOneLocal(l, env);
    #[k::equation(owise)]
    cl_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn CollectOneLocal(l: Term<LocalDecl>, env: Term<LocalEnv>) -> Term<LocalEnv>;

k::equations! {
    for CollectOneLocal;
    use LocalEnvCtor::*;
    use LocalDeclSyntax::*;

    col_empty: (Empty(), env) => env;
    col_named: (Named(id, ty), Env(ids, count, tys)) =>
        Env(
            map::update(ids, IdToString(id), count),
            count + 1,
            AppendNormValTypes(tys, NormValTypeListCtor::Cons(DecodeValType(ty), NormValTypeListCtor::Nil())),
        );
    col_anon: (Anon(vtys), Env(ids, count, tys)) =>
        Env(
            ids,
            count + NormValTypeListLen(DecodeValTypes(vtys)),
            AppendNormValTypes(tys, DecodeValTypes(vtys)),
        );
}

#[k::function(total, internal)]
pub fn DecodeParamsResults(sig: Term<ParamsResults>) -> Term<TypeUseInfo>;

k::equations! {
    for DecodeParamsResults;
    use LocalEnvCtor::*;

    dpr_both: ParamsResultsSyntax::Both(ps, rs) =>
        BuildTypeUseFromLocalEnv(
            -1,
            CollectParams(ps, Env(map::empty(), 0, NormValTypeListCtor::Nil())),
            CollectResults(rs),
        );
    #[k::requires(k::is!(Params, ps))]
    dpr_params: ps =>
        BuildTypeUseFromLocalEnv(
            -1,
            CollectParams(ps, Env(map::empty(), 0, NormValTypeListCtor::Nil())),
            NormValTypeListCtor::Nil(),
        );
    #[k::requires(k::is!(Results, rs))]
    dpr_results: rs =>
        TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), CollectResults(rs));
    #[k::equation(owise)]
    dpr_other: _ =>
        TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil());
}

#[k::function(total, internal)]
pub fn BuildTypeUseFromLocalEnv(
    type_idx: Term<Int>,
    env: Term<LocalEnv>,
    results: Term<NormValTypeList>,
) -> Term<TypeUseInfo>;

k::equations! {
    for BuildTypeUseFromLocalEnv;
    btule: (ti, LocalEnvCtor::Env(ids, _, tys), rs) => TypeUseInfoCtor::Info(ti, tys, ids, rs);
}

#[k::function(total, internal)]
pub fn DecodeFuncType(ft: Term<FuncType>) -> Term<NormFuncType>;

k::equations! {
    for DecodeFuncType;

    dft_empty: FuncTypeSyntax::FuncEmpty() =>
        NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil());
    dft_sig: FuncTypeSyntax::Func(sig) => TypeUseInfoToFuncType(DecodeParamsResults(sig));
}

#[k::function(total, internal)]
pub fn TypeUseInfoToFuncType(info: Term<TypeUseInfo>) -> Term<NormFuncType>;

k::equations! {
    for TypeUseInfoToFuncType;
    tuift: TypeUseInfoCtor::Info(_, ps, _, rs) => NormFuncTypeCtor::FuncType(ps, rs);
}

#[k::function(total, internal)]
pub fn DecodeTypeUse(tu: Term<TypeUse>, env: Term<ModEnv>) -> Term<TypeUseInfo>;

k::equations! {
    for DecodeTypeUse;
    use ModEnvCtor::*;

    dtu_exp: (MultiValueTypeUse::Explicit(idx), Env(types, type_ids, _, _, _, _, _, _, _, _, _, _, _, _, _)) =>
        LookupExplicitTypeUse(ResolveIndex(idx, type_ids), types);
    dtu_exp_sig: (MultiValueTypeUse::ExplicitSig(idx, sig), Env(_, type_ids, _, _, _, _, _, _, _, _, _, _, _, _, _)) =>
        AttachTypeIdx(ResolveIndex(idx, type_ids), DecodeParamsResults(sig));
    #[k::requires(k::is!(ParamsResults, sig))]
    dtu_inline: (sig, _) => DecodeParamsResults(sig);
    #[k::equation(owise)]
    dtu_other: (_, _) =>
        TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil());
}

#[k::function(total, internal)]
pub fn LookupExplicitTypeUse(
    idx: Term<Int>,
    types: Term<Map<Int, NormFuncType>>,
) -> Term<TypeUseInfo>;

k::equations! {
    for LookupExplicitTypeUse;

    #[k::requires(map::in_keys(idx, types) && k::is!(NormFuncType, map::get(types, idx)))]
    letu_found: (idx, types) => ExplicitFuncTypeToInfo(idx, map::get(types, idx));

    #[k::equation(owise)]
    letu_missing: (idx, _) =>
        TypeUseInfoCtor::Info(idx, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil());
}

#[k::function(total, internal)]
pub fn ExplicitFuncTypeToInfo(idx: Term<Int>, ft: Term<NormFuncType>) -> Term<TypeUseInfo>;

k::equations! {
    for ExplicitFuncTypeToInfo;
    efti: (idx, NormFuncTypeCtor::FuncType(ps, rs)) => TypeUseInfoCtor::Info(idx, ps, map::empty(), rs);
}

#[k::function(total, internal)]
pub fn AttachTypeIdx(idx: Term<Int>, info: Term<TypeUseInfo>) -> Term<TypeUseInfo>;

k::equations! {
    for AttachTypeIdx;
    ati: (idx, TypeUseInfoCtor::Info(_, ps, ids, rs)) => TypeUseInfoCtor::Info(idx, ps, ids, rs);
}

/// Find the index of `ft` in `types` (`0..n_types`), or `-1` if absent.
#[k::function(total, internal)]
pub fn FindMatchingType(
    ft: Term<NormFuncType>,
    types: Term<Map<Int, NormFuncType>>,
    i: Term<Int>,
    n: Term<Int>,
) -> Term<Int> {
    if i >= n {
        -1
    } else if map::in_keys(i, types) {
        if k::is!(NormFuncType, map::get(types, i)) {
            if map::get(types, i).eq::<K>(ft) {
                i
            } else {
                FindMatchingType(ft, types, i + 1, n)
            }
        } else {
            FindMatchingType(ft, types, i + 1, n)
        }
    } else {
        FindMatchingType(ft, types, i + 1, n)
    }
}

/// Ensure a `NormFuncType` exists in `ModEnv.types` (deduplicating per Wasm spec).
#[k::function(total, internal)]
pub fn EnsureFuncType(ft: Term<NormFuncType>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnsureFuncType;
    use ModEnvCtor::*;

    #[k::requires(FindMatchingType(ft, types, 0, n_types) >= 0)]
    eft_exists: (ft, Env(types, tids, n_types, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, n_types, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd);

    #[k::equation(owise)]
    eft_add: (ft, Env(types, tids, n_types, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(map::update(types, n_types, ft), tids, n_types + 1, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd);
}

/// Resolve the final type index for a `TypeUseInfo` against `ModEnv`.
#[k::function(total, internal)]
pub fn FinalizeTypeIdx(info: Term<TypeUseInfo>, env: Term<ModEnv>) -> Term<Int>;

k::equations! {
    for FinalizeTypeIdx;
    use ModEnvCtor::*;
    use TypeUseInfoCtor::*;

    #[k::requires(ti >= 0)]
    fti_explicit: (Info(ti, _, _, _), _) => ti;

    #[k::equation(owise)]
    fti_inline: (Info(_, ps, _, rs), Env(types, _, n_types, _, _, _, _, _, _, _, _, _, _, _, _)) =>
        FindMatchingType(NormFuncTypeCtor::FuncType(ps, rs), types, 0, n_types);
}

// ---------------------------------------------------------------------------
// Load/Store opcode classification
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn IsLoadOp(op: Term<LoadStoreOp>) -> Term<Bool>;

k::equations! {
    for IsLoadOp;
    use LoadStoreOpSyntax::*;

    ilo_1: I32Load() => true;
    ilo_2: I64Load() => true;
    ilo_3: F32Load() => true;
    ilo_4: F64Load() => true;
    ilo_5: I32Load8S() => true;
    ilo_6: I32Load8U() => true;
    ilo_7: I32Load16S() => true;
    ilo_8: I32Load16U() => true;
    ilo_9: I64Load8S() => true;
    ilo_10: I64Load8U() => true;
    ilo_11: I64Load16S() => true;
    ilo_12: I64Load16U() => true;
    ilo_13: I64Load32S() => true;
    ilo_14: I64Load32U() => true;
    #[k::equation(owise)]
    ilo_store: _ => false;
}

#[k::function(total, internal)]
pub fn DecodeLoadKind(op: Term<LoadStoreOp>) -> Term<MemLoadKind>;

k::equations! {
    for DecodeLoadKind;
    use LoadStoreOpSyntax::*;
    use MemLoadKindCtor::*;

    dlk_1: I32Load() => I32();
    dlk_2: I64Load() => I64();
    dlk_3: I32Load8S() => I32_8S();
    dlk_4: I32Load8U() => I32_8U();
    dlk_5: I32Load16S() => I32_16S();
    dlk_6: I32Load16U() => I32_16U();
    dlk_7: I64Load8S() => I64_8S();
    dlk_8: I64Load8U() => I64_8U();
    dlk_9: I64Load16S() => I64_16S();
    dlk_10: I64Load16U() => I64_16U();
    dlk_11: I64Load32S() => I64_32S();
    dlk_12: I64Load32U() => I64_32U();
    #[k::equation(owise)]
    dlk_f: _ => FloatUnsupported();
}

#[k::function(total, internal)]
pub fn DecodeStoreKind(op: Term<LoadStoreOp>) -> Term<MemStoreKind>;

k::equations! {
    for DecodeStoreKind;
    use LoadStoreOpSyntax::*;
    use MemStoreKindCtor::*;

    dsk_1: I32Store() => I32();
    dsk_2: I64Store() => I64();
    dsk_3: I32Store8() => I32_8();
    dsk_4: I32Store16() => I32_16();
    dsk_5: I64Store8() => I64_8();
    dsk_6: I64Store16() => I64_16();
    dsk_7: I64Store32() => I64_32();
    #[k::equation(owise)]
    dsk_f: _ => FloatUnsupported();
}

#[k::function(total, internal)]
pub fn MakeMemInstr(op: Term<LoadStoreOp>, offset: Term<Int>) -> Term<NormInstr> {
    if IsLoadOp(op) {
        NormInstrCtor::NLoad(DecodeLoadKind(op), offset)
    } else {
        NormInstrCtor::NStore(DecodeStoreKind(op), offset)
    }
}

// ---------------------------------------------------------------------------
// Instruction elaboration (unfolding FoldedInstr + resolving indices & labels)
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn ResolveBrTableTargets(idxs: Term<Indices>, labels: Term<StrList>) -> Term<IntList>;

k::equations! {
    for ResolveBrTableTargets;

    rbt_cons: (IndicesSeq::Cons(h, t), labels) =>
        IntListCtor::Cons(ResolveLabel(h, labels), ResolveBrTableTargets(t, labels));
    #[k::requires(k::is!(Index, idx))]
    rbt_one: (idx, labels) =>
        IntListCtor::Cons(ResolveLabel(idx, labels), IntListCtor::Nil());
    #[k::equation(owise)]
    rbt_other: (_, _) => IntListCtor::Nil();
}

/// Split a non-empty `IntList` into `(init_targets, last_default)`.
#[k::function(total, internal)]
pub fn IntListInit(xs: Term<IntList>) -> Term<IntList>;

k::equations! {
    for IntListInit;
    use IntListCtor::*;

    ili_one: Cons(_, Nil()) => Nil();
    ili_more: Cons(h, Cons(h2, t)) => Cons(h, IntListInit(Cons(h2, t)));
    #[k::equation(owise)]
    ili_nil: _ => Nil();
}

#[k::function(total, internal)]
pub fn IntListLast(xs: Term<IntList>) -> Term<Int>;

k::equations! {
    for IntListLast;
    use IntListCtor::*;

    ill_one: Cons(h, Nil()) => h;
    ill_more: Cons(_, Cons(h2, t)) => IntListLast(Cons(h2, t));
    #[k::equation(owise)]
    ill_nil: _ => 0;
}

/// Elaborate a single `PlainInstr` into a `NormInstr`.
#[k::function(total, internal)]
pub fn ElabPlainInstr(
    instr: Term<PlainInstr>,
    env: Term<ModEnv>,
    local_ids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstr>;

k::equations! {
    for ElabPlainInstr;
    use BulkMemoryInstr::*;
    use IntBinOpCtor::*;
    use IntUnOpCtor::*;
    use ModEnvCtor::*;
    use MvpInstr::*;
    use NormInstrCtor::*;
    use RefTypesHeapType::*;
    use ReferenceTypesInstr::*;
    use SignExtensionInstr::*;
    use TailCallInstr::*;

    // Control
    epi_unreach: (Unreachable(), _, _, _) => NUnreachable();
    epi_nop:     (Nop(), _, _, _) => NNop();
    epi_br:      (Br(l), _, _, labels) => NBr(ResolveLabel(l, labels));
    epi_br_if:   (BrIf(l), _, _, labels) => NBrIf(ResolveLabel(l, labels));
    epi_br_tbl:  (BrTable(ts), _, _, labels) =>
        NBrTable(IntListInit(ResolveBrTableTargets(ts, labels)), IntListLast(ResolveBrTableTargets(ts, labels)));
    epi_ret:     (Return(), _, _, _) => NReturn();
    epi_call:    (Call(f), Env(_, _, _, fids, _, _, _, _, _, _, _, _, _, _, _), _, _) =>
        NCall(ResolveIndex(f, fids));
    epi_call_ind_empty: (CallIndirectEmpty(), _, _, _) =>
        NCallIndirect(0, NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil()));
    epi_call_ind: (CallIndirect(tu), env, _, _) =>
        NCallIndirect(0, TypeUseInfoToFuncType(DecodeTypeUse(tu, env)));
    epi_call_ind_tbl_empty: (CallIndirectTableEmpty(tbl), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NCallIndirect(ResolveIndex(tbl, tbids), NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil()));
    epi_call_ind_tbl: (CallIndirectTable(tbl, tu), Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd), _, _) =>
        NCallIndirect(
            ResolveIndex(tbl, tbids),
            TypeUseInfoToFuncType(DecodeTypeUse(tu, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd))),
        );
    epi_ret_call: (ReturnCall(f), Env(_, _, _, fids, _, _, _, _, _, _, _, _, _, _, _), _, _) =>
        NReturnCall(ResolveIndex(f, fids));
    epi_ret_call_ind_empty: (ReturnCallIndirectEmpty(), _, _, _) =>
        NReturnCallIndirect(0, NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil()));
    epi_ret_call_ind: (ReturnCallIndirect(tu), env, _, _) =>
        NReturnCallIndirect(0, TypeUseInfoToFuncType(DecodeTypeUse(tu, env)));
    epi_ret_call_ind_tbl_empty: (ReturnCallIndirectTableEmpty(tbl), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NReturnCallIndirect(ResolveIndex(tbl, tbids), NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil()));
    epi_ret_call_ind_tbl: (ReturnCallIndirectTable(tbl, tu), Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd), _, _) =>
        NReturnCallIndirect(
            ResolveIndex(tbl, tbids),
            TypeUseInfoToFuncType(DecodeTypeUse(tu, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd))),
        );

    // Parametric
    epi_drop:        (Drop(), _, _, _) => NDrop();
    epi_select:      (Select(), _, _, _) => NSelect();
    epi_typed_sel:   (TypedSelect(_), _, _, _) => NSelect();

    // Variable
    epi_lget: (LocalGet(x), _, lids, _) => NLocalGet(ResolveIndex(x, lids));
    epi_lset: (LocalSet(x), _, lids, _) => NLocalSet(ResolveIndex(x, lids));
    epi_ltee: (LocalTee(x), _, lids, _) => NLocalTee(ResolveIndex(x, lids));
    epi_gget: (GlobalGet(g), Env(_, _, _, _, _, _, _, _, _, gids, _, _, _, _, _), _, _) =>
        NGlobalGet(ResolveIndex(g, gids));
    epi_gset: (GlobalSet(g), Env(_, _, _, _, _, _, _, _, _, gids, _, _, _, _, _), _, _) =>
        NGlobalSet(ResolveIndex(g, gids));

    // Reference types & tables
    epi_rnull_f:   (RefNull(Func()), _, _, _) => NRefNullFunc();
    epi_rnull_e:   (RefNull(Extern()), _, _, _) => NRefNullExtern();
    epi_risnull:   (RefIsNull(), _, _, _) => NRefIsNull();
    epi_rfunc:     (RefFunc(f), Env(_, _, _, fids, _, _, _, _, _, _, _, _, _, _, _), _, _) =>
        NRefFunc(ResolveIndex(f, fids));
    epi_tget_d:    (TableGetDefault(), _, _, _) => NTableGet(0);
    epi_tget:      (TableGet(t), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NTableGet(ResolveIndex(t, tbids));
    epi_tset_d:    (TableSetDefault(), _, _, _) => NTableSet(0);
    epi_tset:      (TableSet(t), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NTableSet(ResolveIndex(t, tbids));
    epi_tsize_d:   (TableSizeDefault(), _, _, _) => NTableSize(0);
    epi_tsize:     (TableSize(t), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NTableSize(ResolveIndex(t, tbids));
    epi_tgrow_d:   (TableGrowDefault(), _, _, _) => NTableGrow(0);
    epi_tgrow:     (TableGrow(t), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NTableGrow(ResolveIndex(t, tbids));
    epi_tfill_d:   (TableFillDefault(), _, _, _) => NTableFill(0);
    epi_tfill:     (TableFill(t), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NTableFill(ResolveIndex(t, tbids));
    epi_tinit_d:   (TableInit(e), Env(_, _, _, _, _, _, _, _, _, _, _, eids, _, _, _), _, _) =>
        NTableInit(0, ResolveIndex(e, eids));
    epi_tinit:     (TableInitTable(t, e), Env(_, _, _, _, _, tbids, _, _, _, _, _, eids, _, _, _), _, _) =>
        NTableInit(ResolveIndex(t, tbids), ResolveIndex(e, eids));
    epi_edrop:     (ElemDrop(e), Env(_, _, _, _, _, _, _, _, _, _, _, eids, _, _, _), _, _) =>
        NElemDrop(ResolveIndex(e, eids));
    epi_tcopy_d:   (TableCopy(), _, _, _) => NTableCopy(0, 0);
    epi_tcopy:     (TableCopyTable(d, s), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _), _, _) =>
        NTableCopy(ResolveIndex(d, tbids), ResolveIndex(s, tbids));

    // Memory & Bulk Memory
    epi_memop:     (MemOp(op), _, _, _) => MakeMemInstr(op, 0);
    epi_memop_arg: (MemOpArg(op, ma), _, _, _) => MakeMemInstr(op, MemArgOffset(DecodeMemArg(ma, 0, 0)));
    epi_msize:     (MemorySize(), _, _, _) => NMemSize();
    epi_mgrow:     (MemoryGrow(), _, _, _) => NMemGrow();
    epi_minit:     (MemoryInit(d), Env(_, _, _, _, _, _, _, _, _, _, _, _, _, dids, _), _, _) =>
        NMemInit(ResolveIndex(d, dids));
    epi_minit_m:   (MemoryInitMem(_, d), Env(_, _, _, _, _, _, _, _, _, _, _, _, _, dids, _), _, _) =>
        NMemInit(ResolveIndex(d, dids));
    epi_ddrop:     (DataDrop(d), Env(_, _, _, _, _, _, _, _, _, _, _, _, _, dids, _), _, _) =>
        NDataDrop(ResolveIndex(d, dids));
    epi_mcopy:     (MemoryCopy(), _, _, _) => NMemCopy();
    epi_mcopy_m:   (MemoryCopyMem(_, _), _, _, _) => NMemCopy();
    epi_mfill:     (MemoryFill(), _, _, _) => NMemFill();
    epi_mfill_m:   (MemoryFillMem(_), _, _, _) => NMemFill();

    // Constants
    epi_i32c: (I32Const(v), _, _, _) => NI32Const(DecodeIntVal(v));
    epi_i64c: (I64Const(v), _, _, _) => NI64Const(DecodeIntVal(v));

    // i32 ops
    epi_i32_eqz:    (I32Eqz(), _, _, _) => NI32Un(Eqz());
    epi_i32_clz:    (I32Clz(), _, _, _) => NI32Un(Clz());
    epi_i32_ctz:    (I32Ctz(), _, _, _) => NI32Un(Ctz());
    epi_i32_popcnt: (I32Popcnt(), _, _, _) => NI32Un(Popcnt());
    epi_i32_e8s:    (I32Extend8S(), _, _, _) => NI32Un(Extend8S());
    epi_i32_e16s:   (I32Extend16S(), _, _, _) => NI32Un(Extend16S());
    epi_i32_eq:     (I32Eq(), _, _, _) => NI32Bin(Eq());
    epi_i32_ne:     (I32Ne(), _, _, _) => NI32Bin(Ne());
    epi_i32_lts:    (I32LtS(), _, _, _) => NI32Bin(LtS());
    epi_i32_ltu:    (I32LtU(), _, _, _) => NI32Bin(LtU());
    epi_i32_gts:    (I32GtS(), _, _, _) => NI32Bin(GtS());
    epi_i32_gtu:    (I32GtU(), _, _, _) => NI32Bin(GtU());
    epi_i32_les:    (I32LeS(), _, _, _) => NI32Bin(LeS());
    epi_i32_leu:    (I32LeU(), _, _, _) => NI32Bin(LeU());
    epi_i32_ges:    (I32GeS(), _, _, _) => NI32Bin(GeS());
    epi_i32_geu:    (I32GeU(), _, _, _) => NI32Bin(GeU());
    epi_i32_add:    (I32Add(), _, _, _) => NI32Bin(Add());
    epi_i32_sub:    (I32Sub(), _, _, _) => NI32Bin(Sub());
    epi_i32_mul:    (I32Mul(), _, _, _) => NI32Bin(Mul());
    epi_i32_divs:   (I32DivS(), _, _, _) => NI32Bin(DivS());
    epi_i32_divu:   (I32DivU(), _, _, _) => NI32Bin(DivU());
    epi_i32_rems:   (I32RemS(), _, _, _) => NI32Bin(RemS());
    epi_i32_remu:   (I32RemU(), _, _, _) => NI32Bin(RemU());
    epi_i32_and:    (I32And(), _, _, _) => NI32Bin(And());
    epi_i32_or:     (I32Or(), _, _, _) => NI32Bin(Or());
    epi_i32_xor:    (I32Xor(), _, _, _) => NI32Bin(Xor());
    epi_i32_shl:    (I32Shl(), _, _, _) => NI32Bin(Shl());
    epi_i32_shrs:   (I32ShrS(), _, _, _) => NI32Bin(ShrS());
    epi_i32_shru:   (I32ShrU(), _, _, _) => NI32Bin(ShrU());
    epi_i32_rotl:   (I32Rotl(), _, _, _) => NI32Bin(Rotl());
    epi_i32_rotr:   (I32Rotr(), _, _, _) => NI32Bin(Rotr());

    // i64 ops
    epi_i64_eqz:    (I64Eqz(), _, _, _) => NI64Un(Eqz());
    epi_i64_clz:    (I64Clz(), _, _, _) => NI64Un(Clz());
    epi_i64_ctz:    (I64Ctz(), _, _, _) => NI64Un(Ctz());
    epi_i64_popcnt: (I64Popcnt(), _, _, _) => NI64Un(Popcnt());
    epi_i64_e8s:    (I64Extend8S(), _, _, _) => NI64Un(Extend8S());
    epi_i64_e16s:   (I64Extend16S(), _, _, _) => NI64Un(Extend16S());
    epi_i64_e32s:   (I64Extend32S(), _, _, _) => NI64Un(Extend32S());
    epi_i64_eq:     (I64Eq(), _, _, _) => NI64Bin(Eq());
    epi_i64_ne:     (I64Ne(), _, _, _) => NI64Bin(Ne());
    epi_i64_lts:    (I64LtS(), _, _, _) => NI64Bin(LtS());
    epi_i64_ltu:    (I64LtU(), _, _, _) => NI64Bin(LtU());
    epi_i64_gts:    (I64GtS(), _, _, _) => NI64Bin(GtS());
    epi_i64_gtu:    (I64GtU(), _, _, _) => NI64Bin(GtU());
    epi_i64_les:    (I64LeS(), _, _, _) => NI64Bin(LeS());
    epi_i64_leu:    (I64LeU(), _, _, _) => NI64Bin(LeU());
    epi_i64_ges:    (I64GeS(), _, _, _) => NI64Bin(GeS());
    epi_i64_geu:    (I64GeU(), _, _, _) => NI64Bin(GeU());
    epi_i64_add:    (I64Add(), _, _, _) => NI64Bin(Add());
    epi_i64_sub:    (I64Sub(), _, _, _) => NI64Bin(Sub());
    epi_i64_mul:    (I64Mul(), _, _, _) => NI64Bin(Mul());
    epi_i64_divs:   (I64DivS(), _, _, _) => NI64Bin(DivS());
    epi_i64_divu:   (I64DivU(), _, _, _) => NI64Bin(DivU());
    epi_i64_rems:   (I64RemS(), _, _, _) => NI64Bin(RemS());
    epi_i64_remu:   (I64RemU(), _, _, _) => NI64Bin(RemU());
    epi_i64_and:    (I64And(), _, _, _) => NI64Bin(And());
    epi_i64_or:     (I64Or(), _, _, _) => NI64Bin(Or());
    epi_i64_xor:    (I64Xor(), _, _, _) => NI64Bin(Xor());
    epi_i64_shl:    (I64Shl(), _, _, _) => NI64Bin(Shl());
    epi_i64_shrs:   (I64ShrS(), _, _, _) => NI64Bin(ShrS());
    epi_i64_shru:   (I64ShrU(), _, _, _) => NI64Bin(ShrU());
    epi_i64_rotl:   (I64Rotl(), _, _, _) => NI64Bin(Rotl());
    epi_i64_rotr:   (I64Rotr(), _, _, _) => NI64Bin(Rotr());

    // Integer conversions
    epi_wrap:   (I32WrapI64(), _, _, _) => NI32WrapI64();
    epi_ext_s:  (I64ExtendI32S(), _, _, _) => NI64ExtendI32S();
    epi_ext_u:  (I64ExtendI32U(), _, _, _) => NI64ExtendI32U();

    // Floating-point ops (explicitly out of scope for Starstream)
    #[k::equation(owise)]
    epi_float: (_, _, _, _) => NFloatUnsupported();
}

/// Extract `(param_arity, result_arity)` from a `TypeUseInfo`.
#[k::function(total, internal)]
pub fn TypeUseParamArity(info: Term<TypeUseInfo>) -> Term<Int>;

k::equations! {
    for TypeUseParamArity;
    tupa: TypeUseInfoCtor::Info(_, ps, _, _) => NormValTypeListLen(ps);
}

#[k::function(total, internal)]
pub fn TypeUseResultArity(info: Term<TypeUseInfo>) -> Term<Int>;

k::equations! {
    for TypeUseResultArity;
    tura: TypeUseInfoCtor::Info(_, _, _, rs) => NormValTypeListLen(rs);
}

/// Elaborate a `BlockBody` into `NormInstr` (`kind`: `0=block`, `1=loop`).
#[k::function(total, internal)]
pub fn MakeBlockOrLoop(
    kind: Term<Int>,
    p: Term<Int>,
    r: Term<Int>,
    body: Term<NormInstrs>,
) -> Term<NormInstr> {
    if kind == 0 {
        NormInstrCtor::NBlock(p, r, body)
    } else {
        NormInstrCtor::NLoop(p, r, body)
    }
}

#[k::function(total, internal)]
pub fn ElabBlockBody(
    kind: Term<Int>,
    body: Term<BlockBody>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstr>;

k::equations! {
    for ElabBlockBody;

    ebb_typed: (kind, BlockBodySyntax::Typed(tu, ins), env, lids, labels) =>
        MakeBlockOrLoop(
            kind,
            TypeUseParamArity(DecodeTypeUse(tu, env)),
            TypeUseResultArity(DecodeTypeUse(tu, env)),
            ElabInstrs(ins, env, lids, labels),
        );
    #[k::requires(k::is!(TypeUse, tu))]
    ebb_ty_only: (kind, tu, env, _, _) =>
        MakeBlockOrLoop(
            kind,
            TypeUseParamArity(DecodeTypeUse(tu, env)),
            TypeUseResultArity(DecodeTypeUse(tu, env)),
            NormInstrsCtor::Nil(),
        );
    #[k::requires(k::is!(Instrs, ins))]
    ebb_ins_only: (kind, ins, env, lids, labels) =>
        MakeBlockOrLoop(kind, 0, 0, ElabInstrs(ins, env, lids, labels));
    #[k::equation(owise)]
    ebb_other: (kind, _, _, _, _) => MakeBlockOrLoop(kind, 0, 0, NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn ElabBlockTail(
    kind: Term<Int>,
    tail: Term<BlockTail>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstr>;

k::equations! {
    for ElabBlockTail;

    ebt_body: (kind, BlockTailSyntax::Body(body, _), env, lids, labels) =>
        ElabBlockBody(kind, body, env, lids, labels);
    #[k::equation(owise)]
    ebt_empty: (kind, _, _, _, _) => MakeBlockOrLoop(kind, 0, 0, NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn ElabIfEndElse(
    end: Term<IfEnd>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabIfEndElse;
    use ElsePartSyntax::*;

    eie_body: (Body(ins, _), env, lids, labels) => ElabInstrs(ins, env, lids, labels);
    eie_nbody: (NamedBody(_, ins, _), env, lids, labels) => ElabInstrs(ins, env, lids, labels);
    #[k::equation(owise)]
    eie_empty: (_, _, _, _) => NormInstrsCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabIfTail(
    tail: Term<IfTail>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstr>;

k::equations! {
    for ElabIfTail;

    eit_body: (IfTailSyntax::Body(body, end), env, lids, labels) =>
        ElabIfBodyWithElse(body, ElabIfEndElse(end, env, lids, labels), env, lids, labels);
    #[k::requires(k::is!(IfEnd, end))]
    eit_end_only: (end, env, lids, labels) =>
        NormInstrCtor::NIf(0, 0, NormInstrsCtor::Nil(), ElabIfEndElse(end, env, lids, labels));
    #[k::equation(owise)]
    eit_other: (_, _, _, _) => NormInstrCtor::NIf(0, 0, NormInstrsCtor::Nil(), NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn ElabIfBodyWithElse(
    body: Term<BlockBody>,
    else_ins: Term<NormInstrs>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstr>;

k::equations! {
    for ElabIfBodyWithElse;

    eib_typed: (BlockBodySyntax::Typed(tu, ins), e, env, lids, labels) =>
        NormInstrCtor::NIf(
            TypeUseParamArity(DecodeTypeUse(tu, env)),
            TypeUseResultArity(DecodeTypeUse(tu, env)),
            ElabInstrs(ins, env, lids, labels),
            e,
        );
    #[k::requires(k::is!(TypeUse, tu))]
    eib_ty_only: (tu, e, env, _, _) =>
        NormInstrCtor::NIf(
            TypeUseParamArity(DecodeTypeUse(tu, env)),
            TypeUseResultArity(DecodeTypeUse(tu, env)),
            NormInstrsCtor::Nil(),
            e,
        );
    #[k::requires(k::is!(Instrs, ins))]
    eib_ins_only: (ins, e, env, lids, labels) =>
        NormInstrCtor::NIf(0, 0, ElabInstrs(ins, env, lids, labels), e);
    #[k::equation(owise)]
    eib_other: (_, e, _, _, _) => NormInstrCtor::NIf(0, 0, NormInstrsCtor::Nil(), e);
}

#[k::function(total, internal)]
pub fn ElabFoldedThen(
    th: Term<FoldedThen>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabFoldedThen;
    eft_empty: (FoldedThenSyntax::Empty(), _, _, _) => NormInstrsCtor::Nil();
    eft_body:  (FoldedThenSyntax::Body(ins), env, lids, labels) => ElabInstrs(ins, env, lids, labels);
}

#[k::function(total, internal)]
pub fn ElabFoldedElse(
    el: Term<FoldedElse>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabFoldedElse;
    efe_empty: (FoldedElseSyntax::Empty(), _, _, _) => NormInstrsCtor::Nil();
    efe_body:  (FoldedElseSyntax::Body(ins), env, lids, labels) => ElabInstrs(ins, env, lids, labels);
}

#[k::function(total, internal)]
pub fn ElabFoldedIfTail(
    p: Term<Int>,
    r: Term<Int>,
    tail: Term<FoldedIfTail>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstr>;

k::equations! {
    for ElabFoldedIfTail;

    efit_te: (p, r, FoldedIfTailSyntax::ThenElse(th, el), env, lids, labels) =>
        NormInstrCtor::NIf(p, r, ElabFoldedThen(th, env, lids, labels), ElabFoldedElse(el, env, lids, labels));
    #[k::requires(k::is!(FoldedThen, th))]
    efit_t: (p, r, th, env, lids, labels) =>
        NormInstrCtor::NIf(p, r, ElabFoldedThen(th, env, lids, labels), NormInstrsCtor::Nil());
    #[k::equation(owise)]
    efit_other: (p, r, _, _, _, _) => NormInstrCtor::NIf(p, r, NormInstrsCtor::Nil(), NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn ElabFoldedIfWithPrefix(
    prefix: Term<FoldedIfPrefix>,
    tail: Term<FoldedIfTail>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    outer_labels: Term<StrList>,
    inner_labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabFoldedIfWithPrefix;

    efip_tc: (FoldedIfPrefixSyntax::TypedCond(tu, cond), tail, env, lids, ol, il) =>
        AppendNormInstrs(
            ElabFoldedInstrs(cond, env, lids, ol),
            NormInstrsCtor::Cons(
                ElabFoldedIfTail(
                    TypeUseParamArity(DecodeTypeUse(tu, env)),
                    TypeUseResultArity(DecodeTypeUse(tu, env)),
                    tail,
                    env,
                    lids,
                    il,
                ),
                NormInstrsCtor::Nil(),
            ),
        );
    #[k::requires(k::is!(TypeUse, tu))]
    efip_tu: (tu, tail, env, lids, _, il) =>
        NormInstrsCtor::Cons(
            ElabFoldedIfTail(
                TypeUseParamArity(DecodeTypeUse(tu, env)),
                TypeUseResultArity(DecodeTypeUse(tu, env)),
                tail,
                env,
                lids,
                il,
            ),
            NormInstrsCtor::Nil(),
        );
    #[k::requires(k::is!(FoldedInstrs, cond))]
    efip_cond: (cond, tail, env, lids, ol, il) =>
        AppendNormInstrs(
            ElabFoldedInstrs(cond, env, lids, ol),
            NormInstrsCtor::Cons(
                ElabFoldedIfTail(0, 0, tail, env, lids, il),
                NormInstrsCtor::Nil(),
            ),
        );
    #[k::equation(owise)]
    efip_other: (_, _, _, _, _, _) => NormInstrsCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabFoldedInstrs(
    fis: Term<FoldedInstrs>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabFoldedInstrs;

    efis_cons: (FoldedInstrsSeq::Cons(h, t), env, lids, labels) =>
        AppendNormInstrs(ElabFoldedInstr(h, env, lids, labels), ElabFoldedInstrs(t, env, lids, labels));
    #[k::requires(k::is!(FoldedInstr, fi))]
    efis_one: (fi, env, lids, labels) => ElabFoldedInstr(fi, env, lids, labels);
    #[k::equation(owise)]
    efis_other: (_, _, _, _) => NormInstrsCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabFoldedInstr(
    fi: Term<FoldedInstr>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabFoldedInstr;
    use FoldedSyntax::*;

    efi_plain: (Plain(pi), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabPlainInstr(pi, env, lids, labels), NormInstrsCtor::Nil());
    efi_plain_args: (PlainArgs(pi, args), env, lids, labels) =>
        AppendNormInstrs(
            ElabFoldedInstrs(args, env, lids, labels),
            NormInstrsCtor::Cons(ElabPlainInstr(pi, env, lids, labels), NormInstrsCtor::Nil()),
        );
    efi_blk_e: (BlockEmpty(), _, _, _) =>
        NormInstrsCtor::Cons(NormInstrCtor::NBlock(0, 0, NormInstrsCtor::Nil()), NormInstrsCtor::Nil());
    efi_blk: (Block(body), env, lids, labels) =>
        NormInstrsCtor::Cons(
            ElabBlockBody(0, body, env, lids, PushOptLabel(OptLabelCtor::None(), labels)),
            NormInstrsCtor::Nil(),
        );
    efi_blkn_e: (BlockNamedEmpty(_), _, _, _) =>
        NormInstrsCtor::Cons(NormInstrCtor::NBlock(0, 0, NormInstrsCtor::Nil()), NormInstrsCtor::Nil());
    efi_blkn: (BlockNamed(lbl, body), env, lids, labels) =>
        NormInstrsCtor::Cons(
            ElabBlockBody(0, body, env, lids, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels)),
            NormInstrsCtor::Nil(),
        );
    efi_lp_e: (LoopEmpty(), _, _, _) =>
        NormInstrsCtor::Cons(NormInstrCtor::NLoop(0, 0, NormInstrsCtor::Nil()), NormInstrsCtor::Nil());
    efi_lp: (Loop(body), env, lids, labels) =>
        NormInstrsCtor::Cons(
            ElabBlockBody(1, body, env, lids, PushOptLabel(OptLabelCtor::None(), labels)),
            NormInstrsCtor::Nil(),
        );
    efi_lpn_e: (LoopNamedEmpty(_), _, _, _) =>
        NormInstrsCtor::Cons(NormInstrCtor::NLoop(0, 0, NormInstrsCtor::Nil()), NormInstrsCtor::Nil());
    efi_lpn: (LoopNamed(lbl, body), env, lids, labels) =>
        NormInstrsCtor::Cons(
            ElabBlockBody(1, body, env, lids, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels)),
            NormInstrsCtor::Nil(),
        );
    efi_if: (If(tail), env, lids, labels) =>
        NormInstrsCtor::Cons(
            ElabFoldedIfTail(0, 0, tail, env, lids, PushOptLabel(OptLabelCtor::None(), labels)),
            NormInstrsCtor::Nil(),
        );
    efi_if_p: (IfPrefix(prefix, tail), env, lids, labels) =>
        ElabFoldedIfWithPrefix(prefix, tail, env, lids, labels, PushOptLabel(OptLabelCtor::None(), labels));
    efi_ifn: (IfNamed(lbl, tail), env, lids, labels) =>
        NormInstrsCtor::Cons(
            ElabFoldedIfTail(0, 0, tail, env, lids, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels)),
            NormInstrsCtor::Nil(),
        );
    efi_ifn_p: (IfNamedPrefix(lbl, prefix, tail), env, lids, labels) =>
        ElabFoldedIfWithPrefix(prefix, tail, env, lids, labels, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels));
}

#[k::function(total, internal)]
pub fn ElabInstr(
    i: Term<Instr>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabInstr;
    use MvpBlockInstr::*;

    ei_blk:  (Block(tail), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabBlockTail(0, tail, env, lids, PushOptLabel(OptLabelCtor::None(), labels)), NormInstrsCtor::Nil());
    ei_blkn: (BlockNamed(lbl, tail), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabBlockTail(0, tail, env, lids, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels)), NormInstrsCtor::Nil());
    ei_lp:   (Loop(tail), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabBlockTail(1, tail, env, lids, PushOptLabel(OptLabelCtor::None(), labels)), NormInstrsCtor::Nil());
    ei_lpn:  (LoopNamed(lbl, tail), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabBlockTail(1, tail, env, lids, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels)), NormInstrsCtor::Nil());
    ei_if:   (If(tail), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabIfTail(tail, env, lids, PushOptLabel(OptLabelCtor::None(), labels)), NormInstrsCtor::Nil());
    ei_ifn:  (IfNamed(lbl, tail), env, lids, labels) =>
        NormInstrsCtor::Cons(ElabIfTail(tail, env, lids, PushOptLabel(OptLabelCtor::Some(IdToString(lbl)), labels)), NormInstrsCtor::Nil());

    #[k::requires(k::is!(FoldedInstr, fi))]
    ei_folded: (fi, env, lids, labels) => ElabFoldedInstr(fi, env, lids, labels);

    #[k::requires(k::is!(PlainInstr, pi))]
    ei_plain: (pi, env, lids, labels) =>
        NormInstrsCtor::Cons(ElabPlainInstr(pi, env, lids, labels), NormInstrsCtor::Nil());

    #[k::equation(owise)]
    ei_other: (_, _, _, _) => NormInstrsCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabInstrs(
    ins: Term<Instrs>,
    env: Term<ModEnv>,
    lids: Term<Map<string::String, Int>>,
    labels: Term<StrList>,
) -> Term<NormInstrs>;

k::equations! {
    for ElabInstrs;

    eis_cons: (InstrsSeq::Cons(h, t), env, lids, labels) =>
        AppendNormInstrs(ElabInstr(h, env, lids, labels), ElabInstrs(t, env, lids, labels));
    #[k::requires(k::is!(Instr, i))]
    eis_one: (i, env, lids, labels) => ElabInstr(i, env, lids, labels);
    #[k::equation(owise)]
    eis_other: (_, _, _, _) => NormInstrsCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabOffsetExpr(off: Term<OffsetExpr>, env: Term<ModEnv>) -> Term<NormInstrs>;

k::equations! {
    for ElabOffsetExpr;

    eoe_explicit: (OffsetExprSyntax::Offset(ins), env) =>
        ElabInstrs(ins, env, map::empty(), StrListCtor::Nil());
    #[k::requires(k::is!(FoldedInstr, fi))]
    eoe_folded: (fi, env) =>
        ElabFoldedInstr(fi, env, map::empty(), StrListCtor::Nil());
    #[k::equation(owise)]
    eoe_other: (_, _) => NormInstrsCtor::Nil();
}

// ---------------------------------------------------------------------------
// Element list elaboration
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn ElabFuncIndicesAsElemItems(idxs: Term<Indices>, env: Term<ModEnv>) -> Term<NormInstrList>;

k::equations! {
    for ElabFuncIndicesAsElemItems;
    use ModEnvCtor::*;

    efiei_cons: (IndicesSeq::Cons(h, t), Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        NormInstrListCtor::Cons(
            NormInstrsCtor::Cons(NormInstrCtor::NRefFunc(ResolveIndex(h, fids)), NormInstrsCtor::Nil()),
            ElabFuncIndicesAsElemItems(t, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)),
        );
    #[k::requires(k::is!(Index, idx))]
    efiei_one: (idx, Env(_, _, _, fids, _, _, _, _, _, _, _, _, _, _, _)) =>
        NormInstrListCtor::Cons(
            NormInstrsCtor::Cons(NormInstrCtor::NRefFunc(ResolveIndex(idx, fids)), NormInstrsCtor::Nil()),
            NormInstrListCtor::Nil(),
        );
    #[k::equation(owise)]
    efiei_other: (_, _) => NormInstrListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabElemItem(item: Term<ElemItem>, env: Term<ModEnv>) -> Term<NormInstrs>;

k::equations! {
    for ElabElemItem;

    eei_item: (BulkElemItem::Item(ins), env) =>
        ElabInstrs(ins, env, map::empty(), StrListCtor::Nil());
    #[k::requires(k::is!(FoldedInstr, fi))]
    eei_folded: (fi, env) =>
        ElabFoldedInstr(fi, env, map::empty(), StrListCtor::Nil());
    #[k::equation(owise)]
    eei_other: (_, _) => NormInstrsCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabElemItems(items: Term<ElemItems>, env: Term<ModEnv>) -> Term<NormInstrList>;

k::equations! {
    for ElabElemItems;

    eeis_cons: (ElemItemsSeq::Cons(h, t), env) =>
        NormInstrListCtor::Cons(ElabElemItem(h, env), ElabElemItems(t, env));
    #[k::requires(k::is!(ElemItem, it))]
    eeis_one: (it, env) =>
        NormInstrListCtor::Cons(ElabElemItem(it, env), NormInstrListCtor::Nil());
    #[k::equation(owise)]
    eeis_other: (_, _) => NormInstrListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ElabElemList(list: Term<ElemList>, env: Term<ModEnv>) -> Term<NormInstrList>;

k::equations! {
    for ElabElemList;
    use BulkElemList::*;

    eel_fe: (FuncEmpty(), _) => NormInstrListCtor::Nil();
    eel_f:  (Func(idxs), env) => ElabFuncIndicesAsElemItems(idxs, env);
    eel_te: (TypedEmpty(_), _) => NormInstrListCtor::Nil();
    eel_t:  (Typed(_, items), env) => ElabElemItems(items, env);
}

// ---------------------------------------------------------------------------
// InlineExports helper
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn CollectInlineExports(
    exps: Term<InlineExports>,
    kind: Term<Int>,
    idx: Term<Int>,
) -> Term<NormExportList>;

k::equations! {
    for CollectInlineExports;

    cie_cons: (InlineExportsSeq::Cons(InlineExportSyntax::Export(n), t), kind, idx) =>
        NormExportListCtor::Cons(
            NormExportCtor::Export(DecodeWasmString(n), kind, idx),
            CollectInlineExports(t, kind, idx),
        );
    cie_one: (InlineExportSyntax::Export(n), kind, idx) =>
        NormExportListCtor::Cons(
            NormExportCtor::Export(DecodeWasmString(n), kind, idx),
            NormExportListCtor::Nil(),
        );
}

// ---------------------------------------------------------------------------
// Module-level Pass 1: Collect $id environments & types (imports first, then defs)
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn EmptyModEnv() -> Term<ModEnv> {
    ModEnvCtor::Env(
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        0,
        map::empty(),
        0,
        map::empty(),
        0,
        map::empty(),
        0,
        map::empty(),
        0,
        map::empty(),
        0,
    )
}

#[k::function(total, internal)]
pub fn BindOptId(
    name: Term<string::String>,
    idx: Term<Int>,
    m: Term<Map<string::String, Int>>,
) -> Term<Map<string::String, Int>> {
    if name == "" {
        m
    } else {
        map::update(m, name, idx)
    }
}

#[k::function(total, internal)]
pub fn EnvAddType(
    name: Term<string::String>,
    ft: Term<NormFuncType>,
    env: Term<ModEnv>,
) -> Term<ModEnv>;

k::equations! {
    for EnvAddType;
    use ModEnvCtor::*;
    eat: (name, ft, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(map::update(types, nt, ft), BindOptId(name, nt, tids), nt + 1, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd);
}

#[k::function(total, internal)]
pub fn EnvAddFunc(name: Term<string::String>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvAddFunc;
    use ModEnvCtor::*;
    eaf: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, nt, BindOptId(name, nf, fids), nf + 1, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd);
}

#[k::function(total, internal)]
pub fn EnvAddTable(name: Term<string::String>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvAddTable;
    use ModEnvCtor::*;
    eatb: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, nt, fids, nf, BindOptId(name, ntb, tbids), ntb + 1, mids, nm, gids, ng, eids, ne, dids, nd);
}

#[k::function(total, internal)]
pub fn EnvAddMem(name: Term<string::String>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvAddMem;
    use ModEnvCtor::*;
    eam: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, nt, fids, nf, tbids, ntb, BindOptId(name, nm, mids), nm + 1, gids, ng, eids, ne, dids, nd);
}

#[k::function(total, internal)]
pub fn EnvAddGlobal(name: Term<string::String>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvAddGlobal;
    use ModEnvCtor::*;
    eag: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, BindOptId(name, ng, gids), ng + 1, eids, ne, dids, nd);
}

#[k::function(total, internal)]
pub fn EnvAddElem(name: Term<string::String>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvAddElem;
    use ModEnvCtor::*;
    eae: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, BindOptId(name, ne, eids), ne + 1, dids, nd);
}

#[k::function(total, internal)]
pub fn EnvAddData(name: Term<string::String>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvAddData;
    use ModEnvCtor::*;
    ead: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd)) =>
        Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, BindOptId(name, nd, dids), nd + 1);
}

/// Ensure any inline `TypeUse` (without explicit `(type ...)`) is registered in `ModEnv.types`.
#[k::function(total, internal)]
pub fn EnvEnsureTypeUse(tu: Term<TypeUse>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnvEnsureTypeUse;

    eetu_exp:     (MultiValueTypeUse::Explicit(_), env) => env;
    eetu_exp_sig: (MultiValueTypeUse::ExplicitSig(_, _), env) => env;
    #[k::requires(k::is!(ParamsResults, sig))]
    eetu_inline:  (sig, env) => EnsureFuncType(TypeUseInfoToFuncType(DecodeParamsResults(sig)), env);
    #[k::equation(owise)]
    eetu_other:   (_, env) => env;
}

#[k::function(total, internal)]
pub fn EnvEnsureEmptyFuncType(env: Term<ModEnv>) -> Term<ModEnv> {
    EnsureFuncType(
        NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil()),
        env,
    )
}

/// Pass 1.0: collect explicit `(type ...)` definitions first so all explicit type indices are fixed.
#[k::function(total, internal)]
pub fn CollectTypesPass(fs: Term<ModuleFields>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for CollectTypesPass;

    ctp_cons: (ModuleFieldsSeq::Cons(h, t), env) => CollectTypesPass(t, CollectTypeField(h, env));
    #[k::requires(k::is!(ModuleField, f))]
    ctp_one:  (f, env) => CollectTypeField(f, env);
    #[k::equation(owise)]
    ctp_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn CollectTypeField(f: Term<ModuleField>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for CollectTypeField;
    use MvpModuleField::*;

    ctf_t:  (Type(ft), env) => EnvAddType("", DecodeFuncType(ft), env);
    ctf_tn: (TypeNamed(id, ft), env) => EnvAddType(IdToString(id), DecodeFuncType(ft), env);
    #[k::equation(owise)]
    ctf_other: (_, env) => env;
}

/// Detect whether a `FuncInner`/`TableInner`/`MemoryInner`/`GlobalInner` is an inline import.
#[k::function(total, internal)]
pub fn IsFuncSpecImport(spec: Term<FuncSpec>) -> Term<Bool>;

k::equations! {
    for IsFuncSpecImport;
    ifsi_1: FuncSpecSyntax::ImportEmpty(_, _) => true;
    ifsi_2: FuncSpecSyntax::Import(_, _, _) => true;
    #[k::equation(owise)]
    ifsi_no: _ => false;
}

#[k::function(total, internal)]
pub fn IsFuncInnerImport(inner: Term<FuncInner>) -> Term<Bool>;

k::equations! {
    for IsFuncInnerImport;
    ifii_es: FuncInnerSyntax::ExportsSpec(_, spec) => IsFuncSpecImport(spec);
    #[k::requires(k::is!(FuncSpec, spec))]
    ifii_s: spec => IsFuncSpecImport(spec);
    #[k::equation(owise)]
    ifii_no: _ => false;
}

#[k::function(total, internal)]
pub fn IsTableInnerImport(inner: Term<TableInner>) -> Term<Bool>;

k::equations! {
    for IsTableInnerImport;
    itii_es: TableInnerSyntax::ExportsSpec(_, TableSpecSyntax::Import(_, _, _)) => true;
    itii_s:  TableSpecSyntax::Import(_, _, _) => true;
    #[k::equation(owise)]
    itii_no: _ => false;
}

#[k::function(total, internal)]
pub fn IsMemoryInnerImport(inner: Term<MemoryInner>) -> Term<Bool>;

k::equations! {
    for IsMemoryInnerImport;
    imii_es: MemoryInnerSyntax::ExportsSpec(_, MemorySpecSyntax::Import(_, _, _)) => true;
    imii_s:  MemorySpecSyntax::Import(_, _, _) => true;
    #[k::equation(owise)]
    imii_no: _ => false;
}

#[k::function(total, internal)]
pub fn IsTableInnerInlineElem(inner: Term<TableInner>) -> Term<Bool>;

k::equations! {
    for IsTableInnerInlineElem;
    itiie_es1: TableInnerSyntax::ExportsSpec(_, TableSpecSyntax::InlineElemEmpty(_)) => true;
    itiie_es2: TableInnerSyntax::ExportsSpec(_, TableSpecSyntax::InlineElem(_, _)) => true;
    itiie_s1:  TableSpecSyntax::InlineElemEmpty(_) => true;
    itiie_s2:  TableSpecSyntax::InlineElem(_, _) => true;
    #[k::equation(owise)]
    itiie_no:  _ => false;
}

#[k::function(total, internal)]
pub fn IsMemoryInnerInlineData(inner: Term<MemoryInner>) -> Term<Bool>;

k::equations! {
    for IsMemoryInnerInlineData;
    imiid_es1: MemoryInnerSyntax::ExportsSpec(_, MemorySpecSyntax::InlineDataEmpty()) => true;
    imiid_es2: MemoryInnerSyntax::ExportsSpec(_, MemorySpecSyntax::InlineData(_)) => true;
    imiid_s1:  MemorySpecSyntax::InlineDataEmpty() => true;
    imiid_s2:  MemorySpecSyntax::InlineData(_) => true;
    #[k::equation(owise)]
    imiid_no:  _ => false;
}

#[k::function(total, internal)]
pub fn IsGlobalInnerImport(inner: Term<GlobalInner>) -> Term<Bool>;

k::equations! {
    for IsGlobalInnerImport;
    igii_es: GlobalInnerSyntax::ExportsSpec(_, GlobalSpecSyntax::Import(_, _, _)) => true;
    igii_s:  GlobalSpecSyntax::Import(_, _, _) => true;
    #[k::equation(owise)]
    igii_no: _ => false;
}

/// Pass 1.1: collect all imports (explicit and inline) so they receive indices `0..num_imports`.
#[k::function(total, internal)]
pub fn CollectImportsPass(fs: Term<ModuleFields>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for CollectImportsPass;

    cip_cons: (ModuleFieldsSeq::Cons(h, t), env) => CollectImportsPass(t, CollectImportField(h, env));
    #[k::requires(k::is!(ModuleField, f))]
    cip_one:  (f, env) => CollectImportField(f, env);
    #[k::equation(owise)]
    cip_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn CollectImportField(f: Term<ModuleField>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for CollectImportField;
    use MvpModuleField::*;

    cif_imp_fe:   (Import(_, _, MvpImportDesc::FuncEmpty()), env) => EnvAddFunc("", EnvEnsureEmptyFuncType(env));
    cif_imp_f:    (Import(_, _, MvpImportDesc::Func(tu)), env) => EnvAddFunc("", EnvEnsureTypeUse(tu, env));
    cif_imp_fne:  (Import(_, _, MvpImportDesc::FuncNamedEmpty(id)), env) => EnvAddFunc(IdToString(id), EnvEnsureEmptyFuncType(env));
    cif_imp_fn:   (Import(_, _, MvpImportDesc::FuncNamed(id, tu)), env) => EnvAddFunc(IdToString(id), EnvEnsureTypeUse(tu, env));
    cif_imp_t:    (Import(_, _, MvpImportDesc::Table(_)), env) => EnvAddTable("", env);
    cif_imp_tn:   (Import(_, _, MvpImportDesc::TableNamed(id, _)), env) => EnvAddTable(IdToString(id), env);
    cif_imp_m:    (Import(_, _, MvpImportDesc::Memory(_)), env) => EnvAddMem("", env);
    cif_imp_mn:   (Import(_, _, MvpImportDesc::MemoryNamed(id, _)), env) => EnvAddMem(IdToString(id), env);
    cif_imp_g:    (Import(_, _, MvpImportDesc::Global(_)), env) => EnvAddGlobal("", env);
    cif_imp_gn:   (Import(_, _, MvpImportDesc::GlobalNamed(id, _)), env) => EnvAddGlobal(IdToString(id), env);

    #[k::requires(IsFuncInnerImport(inner))]
    cif_in_f:     (Func(inner), env) => EnvAddFunc("", EnsureFuncInnerImportType(inner, env));
    #[k::requires(IsFuncInnerImport(inner))]
    cif_in_fn:    (FuncNamed(id, inner), env) => EnvAddFunc(IdToString(id), EnsureFuncInnerImportType(inner, env));
    #[k::requires(IsTableInnerImport(inner))]
    cif_in_t:     (Table(inner), env) => EnvAddTable("", env);
    #[k::requires(IsTableInnerImport(inner))]
    cif_in_tn:    (TableNamed(id, inner), env) => EnvAddTable(IdToString(id), env);
    #[k::requires(IsMemoryInnerImport(inner))]
    cif_in_m:     (Memory(inner), env) => EnvAddMem("", env);
    #[k::requires(IsMemoryInnerImport(inner))]
    cif_in_mn:    (MemoryNamed(id, inner), env) => EnvAddMem(IdToString(id), env);
    #[k::requires(IsGlobalInnerImport(inner))]
    cif_in_g:     (Global(inner), env) => EnvAddGlobal("", env);
    #[k::requires(IsGlobalInnerImport(inner))]
    cif_in_gn:    (GlobalNamed(id, inner), env) => EnvAddGlobal(IdToString(id), env);

    #[k::equation(owise)]
    cif_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn EnsureFuncInnerImportType(inner: Term<FuncInner>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnsureFuncInnerImportType;

    efiit_es_e: (FuncInnerSyntax::ExportsSpec(_, FuncSpecSyntax::ImportEmpty(_, _)), env) => EnvEnsureEmptyFuncType(env);
    efiit_es:   (FuncInnerSyntax::ExportsSpec(_, FuncSpecSyntax::Import(_, _, tu)), env) => EnvEnsureTypeUse(tu, env);
    efiit_e:    (FuncSpecSyntax::ImportEmpty(_, _), env) => EnvEnsureEmptyFuncType(env);
    efiit_tu:   (FuncSpecSyntax::Import(_, _, tu), env) => EnvEnsureTypeUse(tu, env);
    #[k::equation(owise)]
    efiit_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn EnsureFuncInnerDefType(inner: Term<FuncInner>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnsureFuncInnerDefType;

    efidt_es: (FuncInnerSyntax::ExportsSpec(_, spec), env) => EnsureFuncSpecDefType(spec, env);
    #[k::requires(k::is!(FuncSpec, spec))]
    efidt_s:  (spec, env) => EnsureFuncSpecDefType(spec, env);
    #[k::equation(owise)]
    efidt_other: (_, env) => EnvEnsureEmptyFuncType(env);
}

#[k::function(total, internal)]
pub fn EnsureFuncSpecDefType(spec: Term<FuncSpec>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for EnsureFuncSpecDefType;

    efsdt_tb: (FuncContentSyntax::TypedBody(tu, body), env) =>
        FunctionBodyTypes(body, EnvEnsureTypeUse(tu, env));
    #[k::requires(k::is!(FuncBody, body))]
    untyped_function_body: (body, env) => FunctionBodyTypes(body, EnvEnsureEmptyFuncType(env));
    #[k::requires(k::is!(TypeUse, tu))]
    efsdt_tu: (tu, env) => EnvEnsureTypeUse(tu, env);
    #[k::equation(owise)]
    efsdt_other: (_, env) => EnvEnsureEmptyFuncType(env);
}

// Expand signatures in WAT instruction order. Folded operands precede their
// operator, and a block signature precedes its arms. Explicit type references
// never allocate a slot. Empty and single-result blocks use the short encoding.
#[k::function(total, internal)]
pub fn EnsureBlockSignature(tu: Term<TypeUse>, env: Term<ModEnv>) -> Term<ModEnv> {
    if TypeUseParamArity(DecodeTypeUse(tu, env)) > 0
        || TypeUseResultArity(DecodeTypeUse(tu, env)) > 1
    {
        EnvEnsureTypeUse(tu, env)
    } else {
        env
    }
}

#[k::function(total, internal)]
pub fn FunctionBodyTypes(body: Term<FuncBody>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for FunctionBodyTypes;
    locals_body_types: (FuncBodySyntax::LocalsBody(_, ins), env) => InstructionTypes(ins, env);
    #[k::requires(k::is!(Instrs, ins))]
    function_body_types: (ins, env) => InstructionTypes(ins, env);
    #[k::equation(owise)]
    function_body_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn InstructionTypes(body: Term<Instrs>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for InstructionTypes;
    instruction_types: (InstrsSeq::Cons(i, rest), env) => InstructionTypes(rest, SingleInstructionTypes(i, env));
    #[k::requires(k::is!(Instr, i))]
    last_instruction_types: (i, env) => SingleInstructionTypes(i, env);
    #[k::equation(owise)]
    instruction_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn SingleInstructionTypes(body: Term<Instr>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for SingleInstructionTypes;
    use MvpBlockInstr::*;
    block_types: (Block(t), env) => BlockTailTypes(t, env);
    named_block_types: (BlockNamed(_, t), env) => BlockTailTypes(t, env);
    loop_types: (Loop(t), env) => BlockTailTypes(t, env);
    named_loop_types: (LoopNamed(_, t), env) => BlockTailTypes(t, env);
    if_types: (If(t), env) => IfTailTypes(t, env);
    named_if_types: (IfNamed(_, t), env) => IfTailTypes(t, env);
    #[k::requires(k::is!(FoldedInstr, f))]
    folded_types: (f, env) => FoldedTypes(f, env);
    #[k::requires(k::is!(PlainInstr, i))]
    plain_types: (i, env) => PlainTypes(i, env);
    #[k::equation(owise)]
    single_instruction_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn PlainTypes(body: Term<PlainInstr>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for PlainTypes;
    use MvpInstr::*;
    use ReferenceTypesInstr::*;
    use TailCallInstr::*;
    indirect_types: (CallIndirect(tu), env) => EnvEnsureTypeUse(tu, env);
    table_indirect_types: (CallIndirectTable(_, tu), env) => EnvEnsureTypeUse(tu, env);
    tail_indirect_types: (ReturnCallIndirect(tu), env) => EnvEnsureTypeUse(tu, env);
    tail_table_indirect_types: (ReturnCallIndirectTable(_, tu), env) => EnvEnsureTypeUse(tu, env);
    empty_indirect_types: (CallIndirectEmpty(), env) => EnvEnsureEmptyFuncType(env);
    empty_table_indirect_types: (CallIndirectTableEmpty(_), env) => EnvEnsureEmptyFuncType(env);
    empty_tail_indirect_types: (ReturnCallIndirectEmpty(), env) => EnvEnsureEmptyFuncType(env);
    empty_tail_table_indirect_types: (ReturnCallIndirectTableEmpty(_), env) => EnvEnsureEmptyFuncType(env);
    #[k::equation(owise)]
    plain_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn BlockTailTypes(body: Term<BlockTail>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for BlockTailTypes;
    linear_body_types: (BlockTailSyntax::Body(b, _), env) => BlockBodyTypes(b, env);
    #[k::equation(owise)]
    block_tail_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn BlockBodyTypes(body: Term<BlockBody>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for BlockBodyTypes;
    typed_body_types: (BlockBodySyntax::Typed(tu, ins), env) => InstructionTypes(ins, EnsureBlockSignature(tu, env));
    #[k::requires(k::is!(TypeUse, tu))]
    empty_block_types: (tu, env) => EnsureBlockSignature(tu, env);
    #[k::requires(k::is!(Instrs, ins))]
    body_instruction_types: (ins, env) => InstructionTypes(ins, env);
    #[k::equation(owise)]
    block_body_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn IfTailTypes(body: Term<IfTail>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for IfTailTypes;
    linear_if_types: (IfTailSyntax::Body(b, end), env) => ElseTypes(end, BlockBodyTypes(b, env));
    #[k::requires(k::is!(IfEnd, end))]
    only_else_types: (end, env) => ElseTypes(end, env);
    #[k::equation(owise)]
    if_tail_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn ElseTypes(body: Term<IfEnd>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for ElseTypes;
    else_types: (ElsePartSyntax::Body(ins, _), env) => InstructionTypes(ins, env);
    named_else_types: (ElsePartSyntax::NamedBody(_, ins, _), env) => InstructionTypes(ins, env);
    #[k::equation(owise)]
    else_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn OperandTypes(body: Term<FoldedInstrs>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for OperandTypes;
    operand_types: (FoldedInstrsSeq::Cons(h, t), env) => OperandTypes(t, FoldedTypes(h, env));
    #[k::requires(k::is!(FoldedInstr, f))]
    last_operand_types: (f, env) => FoldedTypes(f, env);
    #[k::equation(owise)]
    operand_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn FoldedTypes(body: Term<FoldedInstr>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for FoldedTypes;
    use FoldedSyntax::*;
    folded_plain_types: (Plain(i), env) => PlainTypes(i, env);
    folded_args_types: (PlainArgs(i, args), env) => PlainTypes(i, OperandTypes(args, env));
    folded_block_types: (Block(b), env) => BlockBodyTypes(b, env);
    folded_named_block_types: (BlockNamed(_, b), env) => BlockBodyTypes(b, env);
    folded_loop_types: (Loop(b), env) => BlockBodyTypes(b, env);
    folded_named_loop_types: (LoopNamed(_, b), env) => BlockBodyTypes(b, env);
    folded_if_types: (If(t), env) => ArmTypes(t, env);
    folded_named_if_types: (IfNamed(_, t), env) => ArmTypes(t, env);
    folded_prefix_types: (IfPrefix(p, t), env) => ArmTypes(t, PrefixTypes(p, env));
    folded_named_prefix_types: (IfNamedPrefix(_, p, t), env) => ArmTypes(t, PrefixTypes(p, env));
    #[k::equation(owise)]
    folded_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn PrefixTypes(body: Term<FoldedIfPrefix>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for PrefixTypes;
    typed_condition_types: (FoldedIfPrefixSyntax::TypedCond(tu, cond), env) => EnsureBlockSignature(tu, OperandTypes(cond, env));
    #[k::requires(k::is!(TypeUse, tu))]
    only_signature_types: (tu, env) => EnsureBlockSignature(tu, env);
    #[k::requires(k::is!(FoldedInstrs, cond))]
    only_condition_types: (cond, env) => OperandTypes(cond, env);
    #[k::equation(owise)]
    prefix_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn ArmTypes(body: Term<FoldedIfTail>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for ArmTypes;
    both_arm_types: (FoldedIfTailSyntax::ThenElse(th, el), env) => FoldedElseTypes(el, ThenTypes(th, env));
    #[k::requires(k::is!(FoldedThen, th))]
    single_arm_types: (th, env) => ThenTypes(th, env);
    #[k::equation(owise)]
    arm_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn ThenTypes(body: Term<FoldedThen>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for ThenTypes;
    then_types: (FoldedThenSyntax::Body(ins), env) => InstructionTypes(ins, env);
    #[k::equation(owise)]
    then_no_types: (_, env) => env;
}

#[k::function(total, internal)]
pub fn FoldedElseTypes(body: Term<FoldedElse>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for FoldedElseTypes;
    folded_else_types: (FoldedElseSyntax::Body(ins), env) => InstructionTypes(ins, env);
    #[k::equation(owise)]
    folded_else_no_types: (_, env) => env;
}

/// Pass 1.2: collect all defined funcs, tables, mems, globals, elems, datas + their implicit types.
#[k::function(total, internal)]
pub fn CollectDefsPass(fs: Term<ModuleFields>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for CollectDefsPass;

    cdp_cons: (ModuleFieldsSeq::Cons(h, t), env) => CollectDefsPass(t, CollectDefField(h, env));
    #[k::requires(k::is!(ModuleField, f))]
    cdp_one:  (f, env) => CollectDefField(f, env);
    #[k::equation(owise)]
    cdp_other: (_, env) => env;
}

#[k::function(total, internal)]
pub fn CollectDefField(f: Term<ModuleField>, env: Term<ModEnv>) -> Term<ModEnv>;

k::equations! {
    for CollectDefField;
    use BulkMemoryModuleField::*;
    use MvpModuleField::*;

    cdf_fe:  (FuncEmpty(), env) => EnvAddFunc("", EnvEnsureEmptyFuncType(env));
    cdf_fne: (FuncNamedEmpty(id), env) => EnvAddFunc(IdToString(id), EnvEnsureEmptyFuncType(env));
    #[k::requires(!IsFuncInnerImport(inner))]
    cdf_f:   (Func(inner), env) => EnvAddFunc("", EnsureFuncInnerDefType(inner, env));
    #[k::requires(!IsFuncInnerImport(inner))]
    cdf_fn:  (FuncNamed(id, inner), env) => EnvAddFunc(IdToString(id), EnsureFuncInnerDefType(inner, env));

    #[k::requires(!IsTableInnerImport(inner) && IsTableInnerInlineElem(inner))]
    cdf_t_ie:  (Table(inner), env) => EnvAddElem("", EnvAddTable("", env));
    #[k::requires(!IsTableInnerImport(inner) && !IsTableInnerInlineElem(inner))]
    cdf_t:     (Table(inner), env) => EnvAddTable("", env);
    #[k::requires(!IsTableInnerImport(inner) && IsTableInnerInlineElem(inner))]
    cdf_tn_ie: (TableNamed(id, inner), env) => EnvAddElem("", EnvAddTable(IdToString(id), env));
    #[k::requires(!IsTableInnerImport(inner) && !IsTableInnerInlineElem(inner))]
    cdf_tn:    (TableNamed(id, inner), env) => EnvAddTable(IdToString(id), env);

    #[k::requires(!IsMemoryInnerImport(inner) && IsMemoryInnerInlineData(inner))]
    cdf_m_id:  (Memory(inner), env) => EnvAddData("", EnvAddMem("", env));
    #[k::requires(!IsMemoryInnerImport(inner) && !IsMemoryInnerInlineData(inner))]
    cdf_m:     (Memory(inner), env) => EnvAddMem("", env);
    #[k::requires(!IsMemoryInnerImport(inner) && IsMemoryInnerInlineData(inner))]
    cdf_mn_id: (MemoryNamed(id, inner), env) => EnvAddData("", EnvAddMem(IdToString(id), env));
    #[k::requires(!IsMemoryInnerImport(inner) && !IsMemoryInnerInlineData(inner))]
    cdf_mn:    (MemoryNamed(id, inner), env) => EnvAddMem(IdToString(id), env);

    #[k::requires(!IsGlobalInnerImport(inner))]
    cdf_g:   (Global(inner), env) => EnvAddGlobal("", env);
    #[k::requires(!IsGlobalInnerImport(inner))]
    cdf_gn:  (GlobalNamed(id, inner), env) => EnvAddGlobal(IdToString(id), env);

    // Elems (MVP + bulk-memory)
    cdf_e1:  (ElemActiveEmpty(_), env) => EnvAddElem("", env);
    cdf_e2:  (ElemActive(_, _), env) => EnvAddElem("", env);
    cdf_e3:  (ElemActiveNamedEmpty(id, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e4:  (ElemActiveNamed(id, _, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e5:  (ElemActiveTableEmpty(_, _), env) => EnvAddElem("", env);
    cdf_e6:  (ElemActiveTable(_, _, _), env) => EnvAddElem("", env);
    cdf_e7:  (ElemActiveTableNamedEmpty(id, _, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e8:  (ElemActiveTableNamed(id, _, _, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e9:  (ElemPassive(_), env) => EnvAddElem("", env);
    cdf_e10: (ElemPassiveNamed(id, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e11: (ElemDeclarative(_), env) => EnvAddElem("", env);
    cdf_e12: (ElemDeclarativeNamed(id, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e13: (ElemActiveList(_, _), env) => EnvAddElem("", env);
    cdf_e14: (ElemActiveListNamed(id, _, _), env) => EnvAddElem(IdToString(id), env);
    cdf_e15: (ElemActiveTableList(_, _, _), env) => EnvAddElem("", env);
    cdf_e16: (ElemActiveTableListNamed(id, _, _, _), env) => EnvAddElem(IdToString(id), env);

    // Datas (MVP + bulk-memory)
    cdf_d1:  (DataActiveEmpty(_), env) => EnvAddData("", env);
    cdf_d2:  (DataActive(_, _), env) => EnvAddData("", env);
    cdf_d3:  (DataActiveNamedEmpty(id, _), env) => EnvAddData(IdToString(id), env);
    cdf_d4:  (DataActiveNamed(id, _, _), env) => EnvAddData(IdToString(id), env);
    cdf_d5:  (DataActiveMemEmpty(_, _), env) => EnvAddData("", env);
    cdf_d6:  (DataActiveMem(_, _, _), env) => EnvAddData("", env);
    cdf_d7:  (DataActiveMemNamedEmpty(id, _, _), env) => EnvAddData(IdToString(id), env);
    cdf_d8:  (DataActiveMemNamed(id, _, _, _), env) => EnvAddData(IdToString(id), env);
    cdf_d9:  (DataPassiveEmpty(), env) => EnvAddData("", env);
    cdf_d10: (DataPassive(_), env) => EnvAddData("", env);
    cdf_d11: (DataPassiveNamedEmpty(id), env) => EnvAddData(IdToString(id), env);
    cdf_d12: (DataPassiveNamed(id, _), env) => EnvAddData(IdToString(id), env);

    #[k::equation(owise)]
    cdf_other: (_, env) => env;
}

// ---------------------------------------------------------------------------
// Module-level Pass 2: Build the complete NormModule
// ---------------------------------------------------------------------------

/// Build a `NormFunc` from a defined `FuncContent` (or empty body).
#[k::function(total, internal)]
pub fn BuildNormFuncFromContent(content: Term<FuncContent>, env: Term<ModEnv>) -> Term<NormFunc>;

k::equations! {
    for BuildNormFuncFromContent;

    bnfc_tb: (FuncContentSyntax::TypedBody(tu, body), env) =>
        BuildNormFuncWithInfo(DecodeTypeUse(tu, env), body, env);
    #[k::requires(k::is!(TypeUse, tu))]
    bnfc_tu: (tu, env) =>
        NormFuncCtor::Func(
            FinalizeTypeIdx(DecodeTypeUse(tu, env), env),
            NormValTypeListCtor::Nil(),
            NormInstrsCtor::Nil(),
        );
    #[k::requires(k::is!(FuncBody, body))]
    bnfc_body: (body, env) =>
        BuildNormFuncWithInfo(
            TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()),
            body,
            env,
        );
    #[k::equation(owise)]
    bnfc_other: (_, _) =>
        NormFuncCtor::Func(0, NormValTypeListCtor::Nil(), NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn BuildNormFuncWithInfo(
    info: Term<TypeUseInfo>,
    body: Term<FuncBody>,
    env: Term<ModEnv>,
) -> Term<NormFunc>;

k::equations! {
    for BuildNormFuncWithInfo;
    use LocalEnvCtor::*;
    use TypeUseInfoCtor::*;

    bnfwi_lb: (Info(ti, ps, pids, rs), FuncBodySyntax::LocalsBody(ls, ins), env) =>
        BuildNormFuncFinish(
            FinalizeTypeIdx(Info(ti, ps, pids, rs), env),
            CollectLocals(ls, Env(pids, NormValTypeListLen(ps), NormValTypeListCtor::Nil())),
            ins,
            env,
        );
    #[k::requires(k::is!(Locals, ls))]
    bnfwi_l: (Info(ti, ps, pids, rs), ls, env) =>
        BuildNormFuncLocalsOnly(
            FinalizeTypeIdx(Info(ti, ps, pids, rs), env),
            CollectLocals(ls, Env(pids, NormValTypeListLen(ps), NormValTypeListCtor::Nil())),
        );
    #[k::requires(k::is!(Instrs, ins))]
    bnfwi_ins: (Info(ti, ps, pids, rs), ins, env) =>
        NormFuncCtor::Func(
            FinalizeTypeIdx(Info(ti, ps, pids, rs), env),
            NormValTypeListCtor::Nil(),
            ElabInstrs(ins, env, pids, StrListCtor::Nil()),
        );
    #[k::equation(owise)]
    bnfwi_other: (info, _, env) =>
        NormFuncCtor::Func(FinalizeTypeIdx(info, env), NormValTypeListCtor::Nil(), NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn BuildNormFuncFinish(
    ty_idx: Term<Int>,
    lenv: Term<LocalEnv>,
    ins: Term<Instrs>,
    env: Term<ModEnv>,
) -> Term<NormFunc>;

k::equations! {
    for BuildNormFuncFinish;
    bnff: (ti, LocalEnvCtor::Env(lids, _, ltys), ins, env) =>
        NormFuncCtor::Func(ti, ltys, ElabInstrs(ins, env, lids, StrListCtor::Nil()));
}

#[k::function(total, internal)]
pub fn BuildNormFuncLocalsOnly(ty_idx: Term<Int>, lenv: Term<LocalEnv>) -> Term<NormFunc>;

k::equations! {
    for BuildNormFuncLocalsOnly;
    bnflo: (ti, LocalEnvCtor::Env(_, _, ltys)) => NormFuncCtor::Func(ti, ltys, NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn BuildNormFuncFromInner(inner: Term<FuncInner>, env: Term<ModEnv>) -> Term<NormFunc>;

k::equations! {
    for BuildNormFuncFromInner;

    bnffi_es: (FuncInnerSyntax::ExportsSpec(_, spec), env) => BuildNormFuncFromSpec(spec, env);
    #[k::requires(k::is!(FuncSpec, spec))]
    bnffi_s:  (spec, env) => BuildNormFuncFromSpec(spec, env);
    #[k::equation(owise)]
    bnffi_e:  (_, env) =>
        NormFuncCtor::Func(
            FinalizeTypeIdx(
                TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()),
                env,
            ),
            NormValTypeListCtor::Nil(),
            NormInstrsCtor::Nil(),
        );
}

#[k::function(total, internal)]
pub fn BuildNormFuncFromSpec(spec: Term<FuncSpec>, env: Term<ModEnv>) -> Term<NormFunc>;

k::equations! {
    for BuildNormFuncFromSpec;

    #[k::requires(k::is!(FuncContent, content))]
    bnffs_c: (content, env) => BuildNormFuncFromContent(content, env);
    #[k::equation(owise)]
    bnffs_other: (_, _) => NormFuncCtor::Func(0, NormValTypeListCtor::Nil(), NormInstrsCtor::Nil());
}

#[k::function(total, internal)]
pub fn ExtractFuncInnerExports(inner: Term<FuncInner>, idx: Term<Int>) -> Term<NormExportList>;

k::equations! {
    for ExtractFuncInnerExports;
    efie_es: (FuncInnerSyntax::ExportsSpec(exps, _), idx) => CollectInlineExports(exps, 0, idx);
    #[k::requires(k::is!(InlineExports, exps))]
    efie_only: (exps, idx) => CollectInlineExports(exps, 0, idx);
    #[k::equation(owise)]
    efie_none: (_, _) => NormExportListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ExtractTableInnerExports(inner: Term<TableInner>, idx: Term<Int>) -> Term<NormExportList>;

k::equations! {
    for ExtractTableInnerExports;
    etie_es: (TableInnerSyntax::ExportsSpec(exps, _), idx) => CollectInlineExports(exps, 1, idx);
    #[k::equation(owise)]
    etie_none: (_, _) => NormExportListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ExtractMemoryInnerExports(inner: Term<MemoryInner>, idx: Term<Int>) -> Term<NormExportList>;

k::equations! {
    for ExtractMemoryInnerExports;
    emie_es: (MemoryInnerSyntax::ExportsSpec(exps, _), idx) => CollectInlineExports(exps, 2, idx);
    #[k::equation(owise)]
    emie_none: (_, _) => NormExportListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ExtractGlobalInnerExports(inner: Term<GlobalInner>, idx: Term<Int>) -> Term<NormExportList>;

k::equations! {
    for ExtractGlobalInnerExports;
    egie_es: (GlobalInnerSyntax::ExportsSpec(exps, _), idx) => CollectInlineExports(exps, 3, idx);
    #[k::equation(owise)]
    egie_none: (_, _) => NormExportListCtor::Nil();
}

#[k::function(total, internal)]
pub fn UnwrapTableSpec(inner: Term<TableInner>) -> Term<TableSpec>;

#[k::equation]
fn uts_es(
    exps: Term<InlineExports>,
    spec: Term<TableSpec>,
    k::term![UnwrapTableSpec(TableInnerSyntax::ExportsSpec(exps, spec))]: Term<TableSpec>,
) -> Term<TableSpec> {
    spec
}

#[k::equation]
fn uts_s(
    spec: Term<TableSpec>,
    k::term![UnwrapTableSpec(spec)]: Term<TableSpec>,
) -> Term<TableSpec> {
    spec
}

#[k::function(total, internal)]
pub fn UnwrapMemorySpec(inner: Term<MemoryInner>) -> Term<MemorySpec>;

#[k::equation]
fn ums_es(
    exps: Term<InlineExports>,
    spec: Term<MemorySpec>,
    k::term![UnwrapMemorySpec(MemoryInnerSyntax::ExportsSpec(exps, spec))]: Term<MemorySpec>,
) -> Term<MemorySpec> {
    spec
}

#[k::equation]
fn ums_s(
    spec: Term<MemorySpec>,
    k::term![UnwrapMemorySpec(spec)]: Term<MemorySpec>,
) -> Term<MemorySpec> {
    spec
}

#[k::function(total, internal)]
pub fn UnwrapGlobalSpec(inner: Term<GlobalInner>) -> Term<GlobalSpec>;

#[k::equation]
fn ugs_es(
    exps: Term<InlineExports>,
    spec: Term<GlobalSpec>,
    k::term![UnwrapGlobalSpec(GlobalInnerSyntax::ExportsSpec(exps, spec))]: Term<GlobalSpec>,
) -> Term<GlobalSpec> {
    spec
}

#[k::equation]
fn ugs_s(
    spec: Term<GlobalSpec>,
    k::term![UnwrapGlobalSpec(spec)]: Term<GlobalSpec>,
) -> Term<GlobalSpec> {
    spec
}

#[k::function(total, internal)]
pub fn BuildImportFromFuncInner(inner: Term<FuncInner>, env: Term<ModEnv>) -> Term<NormImport>;

k::equations! {
    for BuildImportFromFuncInner;

    biffi_es_e: (FuncInnerSyntax::ExportsSpec(_, FuncSpecSyntax::ImportEmpty(m, n)), env) =>
        NormImportCtor::Func(
            DecodeWasmString(m),
            DecodeWasmString(n),
            FinalizeTypeIdx(
                TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()),
                env,
            ),
        );
    biffi_es: (FuncInnerSyntax::ExportsSpec(_, FuncSpecSyntax::Import(m, n, tu)), env) =>
        NormImportCtor::Func(
            DecodeWasmString(m),
            DecodeWasmString(n),
            FinalizeTypeIdx(DecodeTypeUse(tu, env), env),
        );
    biffi_e: (FuncSpecSyntax::ImportEmpty(m, n), env) =>
        NormImportCtor::Func(
            DecodeWasmString(m),
            DecodeWasmString(n),
            FinalizeTypeIdx(
                TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()),
                env,
            ),
        );
    biffi_tu: (FuncSpecSyntax::Import(m, n, tu), env) =>
        NormImportCtor::Func(
            DecodeWasmString(m),
            DecodeWasmString(n),
            FinalizeTypeIdx(DecodeTypeUse(tu, env), env),
        );
    #[k::equation(owise)]
    biffi_other: (_, _) => NormImportCtor::Func("", "", 0);
}

#[k::function(total, internal)]
pub fn BuildNormImport(
    m: Term<WasmString>,
    n: Term<WasmString>,
    desc: Term<ImportDesc>,
    env: Term<ModEnv>,
) -> Term<NormImport>;

k::equations! {
    for BuildNormImport;
    use MvpImportDesc::*;

    bni_fe:  (m, n, FuncEmpty(), env) =>
        NormImportCtor::Func(
            DecodeWasmString(m),
            DecodeWasmString(n),
            FinalizeTypeIdx(
                TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()),
                env,
            ),
        );
    bni_f:   (m, n, Func(tu), env) =>
        NormImportCtor::Func(DecodeWasmString(m), DecodeWasmString(n), FinalizeTypeIdx(DecodeTypeUse(tu, env), env));
    bni_fne: (m, n, FuncNamedEmpty(_), env) =>
        NormImportCtor::Func(
            DecodeWasmString(m),
            DecodeWasmString(n),
            FinalizeTypeIdx(
                TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()),
                env,
            ),
        );
    bni_fn:  (m, n, FuncNamed(_, tu), env) =>
        NormImportCtor::Func(DecodeWasmString(m), DecodeWasmString(n), FinalizeTypeIdx(DecodeTypeUse(tu, env), env));
    bni_t:   (m, n, Table(tt), _) => BuildImpTable(DecodeWasmString(m), DecodeWasmString(n), DecodeTableLimits(tt), DecodeTableRefType(tt));
    bni_tn:  (m, n, TableNamed(_, tt), _) => BuildImpTable(DecodeWasmString(m), DecodeWasmString(n), DecodeTableLimits(tt), DecodeTableRefType(tt));
    bni_m:   (m, n, Memory(mt), _) => BuildImpMem(DecodeWasmString(m), DecodeWasmString(n), DecodeMemLimits(mt));
    bni_mn:  (m, n, MemoryNamed(_, mt), _) => BuildImpMem(DecodeWasmString(m), DecodeWasmString(n), DecodeMemLimits(mt));
    bni_g:   (m, n, Global(gt), _) => NormImportCtor::Global(DecodeWasmString(m), DecodeWasmString(n), IsGlobalMutable(gt), GlobalValType(gt));
    bni_gn:  (m, n, GlobalNamed(_, gt), _) => NormImportCtor::Global(DecodeWasmString(m), DecodeWasmString(n), IsGlobalMutable(gt), GlobalValType(gt));
}

#[k::function(total, internal)]
pub fn BuildImpTable(
    m: Term<string::String>,
    n: Term<string::String>,
    lim: Term<LimitsRec>,
    rt: Term<NormValType>,
) -> Term<NormImport>;

k::equations! {
    for BuildImpTable;
    bit: (m, n, LimitsRecCtor::Limits(lo, hi), rt) => NormImportCtor::Table(m, n, lo, hi, rt);
}

#[k::function(total, internal)]
pub fn BuildImpMem(
    m: Term<string::String>,
    n: Term<string::String>,
    lim: Term<LimitsRec>,
) -> Term<NormImport>;

k::equations! {
    for BuildImpMem;
    bim: (m, n, LimitsRecCtor::Limits(lo, hi)) => NormImportCtor::Mem(m, n, lo, hi);
}

#[k::function(total, internal)]
pub fn BuildNormExport(
    n: Term<WasmString>,
    desc: Term<ExportDesc>,
    env: Term<ModEnv>,
) -> Term<NormExport>;

k::equations! {
    for BuildNormExport;
    use ModEnvCtor::*;
    use MvpExportDesc::*;

    bne_f: (n, Func(i), Env(_, _, _, fids, _, _, _, _, _, _, _, _, _, _, _)) =>
        NormExportCtor::Export(DecodeWasmString(n), 0, ResolveIndex(i, fids));
    bne_t: (n, Table(i), Env(_, _, _, _, _, tbids, _, _, _, _, _, _, _, _, _)) =>
        NormExportCtor::Export(DecodeWasmString(n), 1, ResolveIndex(i, tbids));
    bne_m: (n, Memory(i), Env(_, _, _, _, _, _, _, mids, _, _, _, _, _, _, _)) =>
        NormExportCtor::Export(DecodeWasmString(n), 2, ResolveIndex(i, mids));
    bne_g: (n, Global(i), Env(_, _, _, _, _, _, _, _, _, gids, _, _, _, _, _)) =>
        NormExportCtor::Export(DecodeWasmString(n), 3, ResolveIndex(i, gids));
}

#[k::function(total, internal)]
pub fn CeilPages(len: Term<Int>) -> Term<Int> {
    if len <= 0 {
        0
    } else {
        int::div_euclid(len + PAGE_SIZE - 1, PAGE_SIZE)
    }
}

// Pass 2 accumulator holding running import/def counts and collected sections.
k::sorts! {
    ModBuildAcc: k::KResult;
}

#[k::constructors(sort = ModBuildAcc, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ModBuildAccCtor {
    #[k::syntax("#modAcc({imp_f}, {imp_t}, {imp_m}, {imp_g}, {def_f}, {def_t}, {def_m}, {def_g}, {imports}, {funcs}, {tables}, {mems}, {globals}, {exports}, {start}, {elems}, {datas})")]
    Acc {
        imp_f: Int,
        imp_t: Int,
        imp_m: Int,
        imp_g: Int,
        def_f: Int,
        def_t: Int,
        def_m: Int,
        def_g: Int,
        imports: NormImportList,
        funcs: NormFuncList,
        tables: NormTableList,
        mems: NormMemList,
        globals: NormGlobalList,
        exports: NormExportList,
        start: Int,
        elems: NormElemList,
        datas: NormDataList,
    },
}

/// Count how many imports of each kind exist before defs begin (so inline exports on defs get the right index).
#[k::function(total, internal)]
pub fn CountImportsOfKind(fs: Term<ModuleFields>, kind: Term<Int>) -> Term<Int>;

k::equations! {
    for CountImportsOfKind;

    ciok_cons: (ModuleFieldsSeq::Cons(h, t), k) => CountImportFieldKind(h, k) + CountImportsOfKind(t, k);
    #[k::requires(k::is!(ModuleField, f))]
    ciok_one:  (f, k) => CountImportFieldKind(f, k);
    #[k::equation(owise)]
    ciok_other: (_, _) => 0;
}

#[k::function(total, internal)]
pub fn CountImportFieldKind(f: Term<ModuleField>, kind: Term<Int>) -> Term<Int>;

k::equations! {
    for CountImportFieldKind;
    use MvpModuleField::*;

    cifk_f1: (Import(_, _, MvpImportDesc::FuncEmpty()), 0) => 1;
    cifk_f2: (Import(_, _, MvpImportDesc::Func(_)), 0) => 1;
    cifk_f3: (Import(_, _, MvpImportDesc::FuncNamedEmpty(_)), 0) => 1;
    cifk_f4: (Import(_, _, MvpImportDesc::FuncNamed(_, _)), 0) => 1;
    cifk_t1: (Import(_, _, MvpImportDesc::Table(_)), 1) => 1;
    cifk_t2: (Import(_, _, MvpImportDesc::TableNamed(_, _)), 1) => 1;
    cifk_m1: (Import(_, _, MvpImportDesc::Memory(_)), 2) => 1;
    cifk_m2: (Import(_, _, MvpImportDesc::MemoryNamed(_, _)), 2) => 1;
    cifk_g1: (Import(_, _, MvpImportDesc::Global(_)), 3) => 1;
    cifk_g2: (Import(_, _, MvpImportDesc::GlobalNamed(_, _)), 3) => 1;
    #[k::requires(IsFuncInnerImport(inner))]
    cifk_if1: (Func(inner), 0) => 1;
    #[k::requires(IsFuncInnerImport(inner))]
    cifk_if2: (FuncNamed(_, inner), 0) => 1;
    #[k::requires(IsTableInnerImport(inner))]
    cifk_it1: (Table(inner), 1) => 1;
    #[k::requires(IsTableInnerImport(inner))]
    cifk_it2: (TableNamed(_, inner), 1) => 1;
    #[k::requires(IsMemoryInnerImport(inner))]
    cifk_im1: (Memory(inner), 2) => 1;
    #[k::requires(IsMemoryInnerImport(inner))]
    cifk_im2: (MemoryNamed(_, inner), 2) => 1;
    #[k::requires(IsGlobalInnerImport(inner))]
    cifk_ig1: (Global(inner), 3) => 1;
    #[k::requires(IsGlobalInnerImport(inner))]
    cifk_ig2: (GlobalNamed(_, inner), 3) => 1;
    #[k::equation(owise)]
    cifk_zero: (_, _) => 0;
}

#[k::function(total, internal)]
pub fn BuildFieldsPass(
    fs: Term<ModuleFields>,
    env: Term<ModEnv>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildFieldsPass;

    bfp_cons: (ModuleFieldsSeq::Cons(h, t), env, acc) => BuildFieldsPass(t, env, BuildOneField(h, env, acc));
    #[k::requires(k::is!(ModuleField, f))]
    bfp_one:  (f, env, acc) => BuildOneField(f, env, acc);
    #[k::equation(owise)]
    bfp_other: (_, _, acc) => acc;
}

#[k::function(total, internal)]
pub fn BuildOneField(
    f: Term<ModuleField>,
    env: Term<ModEnv>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildOneField;
    use BulkMemoryModuleField::*;
    use ModBuildAccCtor::*;
    use ModEnvCtor::*;
    use MvpModuleField::*;

    // Explicit imports
    bof_imp: (Import(m, n, desc), env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn + CountImportFieldKind(Import(m, n, desc), 0),
            itb + CountImportFieldKind(Import(m, n, desc), 1),
            imm + CountImportFieldKind(Import(m, n, desc), 2),
            igl + CountImportFieldKind(Import(m, n, desc), 3),
            dfn, dtb, dmm, dgl,
            AppendNormImports(imps, NormImportListCtor::Cons(BuildNormImport(m, n, desc, env), NormImportListCtor::Nil())),
            fns, tbls, mems, glbs, exps, st, elms, dats,
        );

    // Functions (empty, inline-import, defined)
    bof_fe: (FuncEmpty(), env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn + 1, dtb, dmm, dgl, imps,
            AppendNormFuncs(
                fns,
                NormFuncListCtor::Cons(
                    NormFuncCtor::Func(
                        FinalizeTypeIdx(TypeUseInfoCtor::Info(-1, NormValTypeListCtor::Nil(), map::empty(), NormValTypeListCtor::Nil()), env),
                        NormValTypeListCtor::Nil(),
                        NormInstrsCtor::Nil(),
                    ),
                    NormFuncListCtor::Nil(),
                ),
            ),
            tbls, mems, glbs, exps, st, elms, dats,
        );
    bof_fne: (FuncNamedEmpty(_), env, acc) => BuildOneField(FuncEmpty(), env, acc);

    #[k::requires(IsFuncInnerImport(inner))]
    bof_f_imp: (Func(inner), env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn + 1, itb, imm, igl, dfn, dtb, dmm, dgl,
            AppendNormImports(imps, NormImportListCtor::Cons(BuildImportFromFuncInner(inner, env), NormImportListCtor::Nil())),
            fns, tbls, mems, glbs,
            AppendNormExports(exps, ExtractFuncInnerExports(inner, ifn)),
            st, elms, dats,
        );
    #[k::requires(IsFuncInnerImport(inner))]
    bof_fn_imp: (FuncNamed(_, inner), env, acc) => BuildOneField(Func(inner), env, acc);

    #[k::requires(!IsFuncInnerImport(inner))]
    bof_f_def: (Func(inner), env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn + 1, dtb, dmm, dgl, imps,
            AppendNormFuncs(fns, NormFuncListCtor::Cons(BuildNormFuncFromInner(inner, env), NormFuncListCtor::Nil())),
            tbls, mems, glbs,
            AppendNormExports(exps, ExtractFuncInnerExports(inner, dfn)),
            st, elms, dats,
        );
    #[k::requires(!IsFuncInnerImport(inner))]
    bof_fn_def: (FuncNamed(_, inner), env, acc) => BuildOneField(Func(inner), env, acc);

    // Tables (inline-import, defined, inline-elem)
    bof_tbl:  (Table(inner), env, acc) => BuildTableSpecField(UnwrapTableSpec(inner), ExtractTableInnerExports(inner, 0), inner, env, acc);
    bof_tbln: (TableNamed(_, inner), env, acc) => BuildOneField(Table(inner), env, acc);

    // Memories (inline-import, defined, inline-data)
    bof_mem:  (Memory(inner), env, acc) => BuildMemorySpecField(UnwrapMemorySpec(inner), inner, env, acc);
    bof_memn: (MemoryNamed(_, inner), env, acc) => BuildOneField(Memory(inner), env, acc);

    // Globals (inline-import, defined)
    bof_glb:  (Global(inner), env, acc) => BuildGlobalSpecField(UnwrapGlobalSpec(inner), inner, env, acc);
    bof_glbn: (GlobalNamed(_, inner), env, acc) => BuildOneField(Global(inner), env, acc);

    // Exports & Start
    bof_exp: (Export(n, desc), env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs,
            AppendNormExports(exps, NormExportListCtor::Cons(BuildNormExport(n, desc, env), NormExportListCtor::Nil())),
            st, elms, dats,
        );
    bof_start: (Start(idx), Env(_, _, _, fids, _, _, _, _, _, _, _, _, _, _, _), Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, _, elms, dats)) =>
        Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, ResolveIndex(idx, fids), elms, dats);

    // Active / Passive / Declarative Elements
    bof_e1:  (ElemActiveEmpty(off), env, acc) => AddElemToAcc(NormElemCtor::Active(0, ElabOffsetExpr(off, env), NormInstrListCtor::Nil()), acc);
    bof_e2:  (ElemActive(off, idxs), env, acc) => AddElemToAcc(NormElemCtor::Active(0, ElabOffsetExpr(off, env), ElabFuncIndicesAsElemItems(idxs, env)), acc);
    bof_e3:  (ElemActiveNamedEmpty(_, off), env, acc) => AddElemToAcc(NormElemCtor::Active(0, ElabOffsetExpr(off, env), NormInstrListCtor::Nil()), acc);
    bof_e4:  (ElemActiveNamed(_, off, idxs), env, acc) => AddElemToAcc(NormElemCtor::Active(0, ElabOffsetExpr(off, env), ElabFuncIndicesAsElemItems(idxs, env)), acc);
    bof_e5:  (ElemActiveTableEmpty(tbl, off), Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd), acc) =>
        AddElemToAcc(NormElemCtor::Active(ResolveIndex(tbl, tbids), ElabOffsetExpr(off, Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd)), NormInstrListCtor::Nil()), acc);
    bof_e6:  (ElemActiveTable(tbl, off, idxs), Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd), acc) =>
        AddElemToAcc(NormElemCtor::Active(ResolveIndex(tbl, tbids), ElabOffsetExpr(off, Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd)), ElabFuncIndicesAsElemItems(idxs, Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd))), acc);
    bof_e7:  (ElemActiveTableNamedEmpty(_, tbl, off), env, acc) => BuildOneField(ElemActiveTableEmpty(tbl, off), env, acc);
    bof_e8:  (ElemActiveTableNamed(_, tbl, off, idxs), env, acc) => BuildOneField(ElemActiveTable(tbl, off, idxs), env, acc);
    bof_e9:  (ElemPassive(l), env, acc) => AddElemToAcc(NormElemCtor::Passive(ElabElemList(l, env)), acc);
    bof_e10: (ElemPassiveNamed(_, l), env, acc) => AddElemToAcc(NormElemCtor::Passive(ElabElemList(l, env)), acc);
    bof_e11: (ElemDeclarative(_), _, acc) => AddElemToAcc(NormElemCtor::Declarative(), acc);
    bof_e12: (ElemDeclarativeNamed(_, _), _, acc) => AddElemToAcc(NormElemCtor::Declarative(), acc);
    bof_e13: (ElemActiveList(off, l), env, acc) => AddElemToAcc(NormElemCtor::Active(0, ElabOffsetExpr(off, env), ElabElemList(l, env)), acc);
    bof_e14: (ElemActiveListNamed(_, off, l), env, acc) => AddElemToAcc(NormElemCtor::Active(0, ElabOffsetExpr(off, env), ElabElemList(l, env)), acc);
    bof_e15: (ElemActiveTableList(tbl, off, l), Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd), acc) =>
        AddElemToAcc(NormElemCtor::Active(ResolveIndex(tbl, tbids), ElabOffsetExpr(off, Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd)), ElabElemList(l, Env(t, ti, nt, fi, nf, tbids, ntb, mi, nm, gi, ng, ei, ne, di, nd))), acc);
    bof_e16: (ElemActiveTableListNamed(_, tbl, off, l), env, acc) => BuildOneField(ElemActiveTableList(tbl, off, l), env, acc);

    // Active / Passive Datas
    bof_d1:  (DataActiveEmpty(off), env, acc) => AddDataToAcc(NormDataCtor::Active(0, ElabOffsetExpr(off, env), bytes::empty()), acc);
    bof_d2:  (DataActive(off, bs), env, acc) => AddDataToAcc(NormDataCtor::Active(0, ElabOffsetExpr(off, env), DecodeWasmStringsBytes(bs)), acc);
    bof_d3:  (DataActiveNamedEmpty(_, off), env, acc) => AddDataToAcc(NormDataCtor::Active(0, ElabOffsetExpr(off, env), bytes::empty()), acc);
    bof_d4:  (DataActiveNamed(_, off, bs), env, acc) => AddDataToAcc(NormDataCtor::Active(0, ElabOffsetExpr(off, env), DecodeWasmStringsBytes(bs)), acc);
    bof_d5:  (DataActiveMemEmpty(mem, off), Env(t, ti, nt, fi, nf, tbi, ntb, mids, nm, gi, ng, ei, ne, di, nd), acc) =>
        AddDataToAcc(NormDataCtor::Active(ResolveIndex(mem, mids), ElabOffsetExpr(off, Env(t, ti, nt, fi, nf, tbi, ntb, mids, nm, gi, ng, ei, ne, di, nd)), bytes::empty()), acc);
    bof_d6:  (DataActiveMem(mem, off, bs), Env(t, ti, nt, fi, nf, tbi, ntb, mids, nm, gi, ng, ei, ne, di, nd), acc) =>
        AddDataToAcc(NormDataCtor::Active(ResolveIndex(mem, mids), ElabOffsetExpr(off, Env(t, ti, nt, fi, nf, tbi, ntb, mids, nm, gi, ng, ei, ne, di, nd)), DecodeWasmStringsBytes(bs)), acc);
    bof_d7:  (DataActiveMemNamedEmpty(_, mem, off), env, acc) => BuildOneField(DataActiveMemEmpty(mem, off), env, acc);
    bof_d8:  (DataActiveMemNamed(_, mem, off, bs), env, acc) => BuildOneField(DataActiveMem(mem, off, bs), env, acc);
    bof_d9:  (DataPassiveEmpty(), _, acc) => AddDataToAcc(NormDataCtor::Passive(bytes::empty()), acc);
    bof_d10: (DataPassive(bs), _, acc) => AddDataToAcc(NormDataCtor::Passive(DecodeWasmStringsBytes(bs)), acc);
    bof_d11: (DataPassiveNamedEmpty(_), _, acc) => AddDataToAcc(NormDataCtor::Passive(bytes::empty()), acc);
    bof_d12: (DataPassiveNamed(_, bs), _, acc) => AddDataToAcc(NormDataCtor::Passive(DecodeWasmStringsBytes(bs)), acc);

    #[k::equation(owise)]
    bof_other: (_, _, acc) => acc;
}

#[k::function(total, internal)]
pub fn AddElemToAcc(e: Term<NormElem>, acc: Term<ModBuildAcc>) -> Term<ModBuildAcc>;

k::equations! {
    for AddElemToAcc;
    use ModBuildAccCtor::*;
    aeta: (e, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, AppendNormElems(elms, NormElemListCtor::Cons(e, NormElemListCtor::Nil())), dats);
}

#[k::function(total, internal)]
pub fn AddDataToAcc(d: Term<NormData>, acc: Term<ModBuildAcc>) -> Term<ModBuildAcc>;

k::equations! {
    for AddDataToAcc;
    use ModBuildAccCtor::*;
    adta: (d, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, AppendNormDatas(dats, NormDataListCtor::Cons(d, NormDataListCtor::Nil())));
}

#[k::function(total, internal)]
pub fn BuildTableSpecField(
    spec: Term<TableSpec>,
    _unused: Term<NormExportList>,
    inner: Term<TableInner>,
    env: Term<ModEnv>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildTableSpecField;
    use ModBuildAccCtor::*;
    use TableSpecSyntax::*;

    btsf_imp: (Import(m, n, tt), _, inner, _, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb + 1, imm, igl, dfn, dtb, dmm, dgl,
            AppendNormImports(imps, NormImportListCtor::Cons(BuildImpTable(DecodeWasmString(m), DecodeWasmString(n), DecodeTableLimits(tt), DecodeTableRefType(tt)), NormImportListCtor::Nil())),
            fns, tbls, mems, glbs,
            AppendNormExports(exps, ExtractTableInnerExports(inner, itb)),
            st, elms, dats,
        );
    btsf_def: (Defined(tt), _, inner, _, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn, dtb + 1, dmm, dgl, imps, fns,
            AppendNormTables(tbls, NormTableListCtor::Cons(LimitsToNormTable(DecodeTableLimits(tt), DecodeTableRefType(tt)), NormTableListCtor::Nil())),
            mems, glbs,
            AppendNormExports(exps, ExtractTableInnerExports(inner, dtb)),
            st, elms, dats,
        );
    btsf_ie_e: (InlineElemEmpty(rt), _, inner, _, acc) =>
        BuildInlineElemTableAcc(
            DecodeRefType(rt),
            NormInstrListCtor::Nil(),
            inner,
            acc,
        );
    btsf_ie: (InlineElem(rt, funcs), _, inner, env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        BuildInlineElemTableAcc(
            DecodeRefType(rt),
            ElabFuncIndicesAsElemItems(funcs, env),
            inner,
            Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats),
        );
}

#[k::function(total, internal)]
pub fn BuildInlineElemTableAcc(
    rt: Term<NormValType>,
    items: Term<NormInstrList>,
    inner: Term<TableInner>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildInlineElemTableAcc;
    use ModBuildAccCtor::*;
    bieta: (rt, items, inner, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn, dtb + 1, dmm, dgl, imps, fns,
            AppendNormTables(tbls, NormTableListCtor::Cons(NormTableCtor::Table(NormInstrListLen(items), NormInstrListLen(items), rt), NormTableListCtor::Nil())),
            mems, glbs,
            AppendNormExports(exps, ExtractTableInnerExports(inner, dtb)),
            st,
            AppendNormElems(
                elms,
                NormElemListCtor::Cons(
                    NormElemCtor::Active(dtb, NormInstrsCtor::Cons(NormInstrCtor::NI32Const(0), NormInstrsCtor::Nil()), items),
                    NormElemListCtor::Nil(),
                ),
            ),
            dats,
        );
}

#[k::function(total, internal)]
pub fn LimitsToNormTable(lim: Term<LimitsRec>, rt: Term<NormValType>) -> Term<NormTable>;

k::equations! {
    for LimitsToNormTable;
    ltnt: (LimitsRecCtor::Limits(lo, hi), rt) => NormTableCtor::Table(lo, hi, rt);
}

#[k::function(total, internal)]
pub fn LimitsToNormMem(lim: Term<LimitsRec>) -> Term<NormMem>;

k::equations! {
    for LimitsToNormMem;
    ltnm: LimitsRecCtor::Limits(lo, hi) => NormMemCtor::Mem(lo, hi);
}

#[k::function(total, internal)]
pub fn BuildMemorySpecField(
    spec: Term<MemorySpec>,
    inner: Term<MemoryInner>,
    _env: Term<ModEnv>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildMemorySpecField;
    use MemorySpecSyntax::*;
    use ModBuildAccCtor::*;

    bmsf_imp: (Import(m, n, mt), inner, _, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm + 1, igl, dfn, dtb, dmm, dgl,
            AppendNormImports(imps, NormImportListCtor::Cons(BuildImpMem(DecodeWasmString(m), DecodeWasmString(n), DecodeMemLimits(mt)), NormImportListCtor::Nil())),
            fns, tbls, mems, glbs,
            AppendNormExports(exps, ExtractMemoryInnerExports(inner, imm)),
            st, elms, dats,
        );
    bmsf_def: (Defined(mt), inner, _, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn, dtb, dmm + 1, dgl, imps, fns, tbls,
            AppendNormMems(mems, NormMemListCtor::Cons(LimitsToNormMem(DecodeMemLimits(mt)), NormMemListCtor::Nil())),
            glbs,
            AppendNormExports(exps, ExtractMemoryInnerExports(inner, dmm)),
            st, elms, dats,
        );
    bmsf_id_e: (InlineDataEmpty(), inner, _, acc) =>
        BuildInlineDataMemAcc(bytes::empty(), inner, acc);
    bmsf_id: (InlineData(bs), inner, _, acc) =>
        BuildInlineDataMemAcc(DecodeWasmStringsBytes(bs), inner, acc);
}

#[k::function(total, internal)]
pub fn BuildInlineDataMemAcc(
    data_bytes: Term<Bytes>,
    inner: Term<MemoryInner>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildInlineDataMemAcc;
    use ModBuildAccCtor::*;
    bidma: (db, inner, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn, dtb, dmm + 1, dgl, imps, fns, tbls,
            AppendNormMems(mems, NormMemListCtor::Cons(NormMemCtor::Mem(CeilPages(bytes::length(db)), CeilPages(bytes::length(db))), NormMemListCtor::Nil())),
            glbs,
            AppendNormExports(exps, ExtractMemoryInnerExports(inner, dmm)),
            st, elms,
            AppendNormDatas(
                dats,
                NormDataListCtor::Cons(
                    NormDataCtor::Active(dmm, NormInstrsCtor::Cons(NormInstrCtor::NI32Const(0), NormInstrsCtor::Nil()), db),
                    NormDataListCtor::Nil(),
                ),
            ),
        );
}

#[k::function(total, internal)]
pub fn BuildGlobalSpecField(
    spec: Term<GlobalSpec>,
    inner: Term<GlobalInner>,
    env: Term<ModEnv>,
    acc: Term<ModBuildAcc>,
) -> Term<ModBuildAcc>;

k::equations! {
    for BuildGlobalSpecField;
    use GlobalSpecSyntax::*;
    use ModBuildAccCtor::*;

    bgsf_imp: (Import(m, n, gt), inner, _, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl + 1, dfn, dtb, dmm, dgl,
            AppendNormImports(imps, NormImportListCtor::Cons(NormImportCtor::Global(DecodeWasmString(m), DecodeWasmString(n), IsGlobalMutable(gt), GlobalValType(gt)), NormImportListCtor::Nil())),
            fns, tbls, mems, glbs,
            AppendNormExports(exps, ExtractGlobalInnerExports(inner, igl)),
            st, elms, dats,
        );
    bgsf_def: (Defined(gt, init), inner, env, Acc(ifn, itb, imm, igl, dfn, dtb, dmm, dgl, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        Acc(
            ifn, itb, imm, igl, dfn, dtb, dmm, dgl + 1, imps, fns, tbls, mems,
            AppendNormGlobals(glbs, NormGlobalListCtor::Cons(NormGlobalCtor::Global(IsGlobalMutable(gt), GlobalValType(gt), ElabInstrs(init, env, map::empty(), StrListCtor::Nil())), NormGlobalListCtor::Nil())),
            AppendNormExports(exps, ExtractGlobalInnerExports(inner, dgl)),
            st, elms, dats,
        );
}

/// Top-level entry point: elaborate `ModuleFields` (with optional module `$id`) into `NormModule`.
#[k::function(total, internal)]
pub fn ElaborateModuleFields(
    name: Term<string::String>,
    fs: Term<ModuleFields>,
) -> Term<NormModule> {
    FinalizeNormModule(
        name,
        CollectDefsPass(
            fs,
            CollectImportsPass(fs, CollectTypesPass(fs, EmptyModEnv())),
        ),
        fs,
    )
}

#[k::function(total, internal)]
pub fn FinalizeNormModule(
    name: Term<string::String>,
    env: Term<ModEnv>,
    fs: Term<ModuleFields>,
) -> Term<NormModule>;

k::equations! {
    for FinalizeNormModule;
    use ModEnvCtor::*;
    fnm: (name, Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd), fs) =>
        AccToNormModule(
            name,
            types,
            BuildFieldsPass(
                fs,
                Env(types, tids, nt, fids, nf, tbids, ntb, mids, nm, gids, ng, eids, ne, dids, nd),
                ModBuildAccCtor::Acc(
                    0, 0, 0, 0,
                    CountImportsOfKind(fs, 0),
                    CountImportsOfKind(fs, 1),
                    CountImportsOfKind(fs, 2),
                    CountImportsOfKind(fs, 3),
                    NormImportListCtor::Nil(),
                    NormFuncListCtor::Nil(),
                    NormTableListCtor::Nil(),
                    NormMemListCtor::Nil(),
                    NormGlobalListCtor::Nil(),
                    NormExportListCtor::Nil(),
                    -1,
                    NormElemListCtor::Nil(),
                    NormDataListCtor::Nil(),
                ),
            ),
        );
}

#[k::function(total, internal)]
pub fn AccToNormModule(
    name: Term<string::String>,
    types: Term<Map<Int, NormFuncType>>,
    acc: Term<ModBuildAcc>,
) -> Term<NormModule>;

k::equations! {
    for AccToNormModule;
    use ModBuildAccCtor::*;
    atnm: (name, types, Acc(_, _, _, _, _, _, _, _, imps, fns, tbls, mems, glbs, exps, st, elms, dats)) =>
        NormModuleCtor::Module(name, types, imps, fns, tbls, mems, glbs, exps, st, elms, dats);
}

/// Top-level entry point: elaborate any concrete `Module` into `NormModule`.
#[k::function(total, internal)]
pub fn ElaborateModule(m: Term<Module>) -> Term<NormModule>;

k::equations! {
    for ElaborateModule;
    use MvpModule::*;

    em_empty:   Empty() => EmptyNormModule("");
    em_emptyn:  EmptyNamed(id) => EmptyNormModule(IdToString(id));
    em_text:    Text(fs) => ElaborateModuleFields("", fs);
    em_textn:   TextNamed(id, fs) => ElaborateModuleFields(IdToString(id), fs);
    em_bin:     Binary(_) => EmptyNormModule("");
    em_binn:    BinaryNamed(id, _) => EmptyNormModule(IdToString(id));
    em_quote:   Quote(_) => EmptyNormModule("");
    em_quoten:  QuoteNamed(id, _) => EmptyNormModule(IdToString(id));
}

#[k::function(total, internal)]
pub fn EmptyNormModule(name: Term<string::String>) -> Term<NormModule> {
    NormModuleCtor::Module(
        name,
        map::empty(),
        NormImportListCtor::Nil(),
        NormFuncListCtor::Nil(),
        NormTableListCtor::Nil(),
        NormMemListCtor::Nil(),
        NormGlobalListCtor::Nil(),
        NormExportListCtor::Nil(),
        -1,
        NormElemListCtor::Nil(),
        NormDataListCtor::Nil(),
    )
}
