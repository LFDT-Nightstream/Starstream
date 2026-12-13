//! Core WebAssembly module instantiation and execution semantics.
//!
//! Covers MVP + `mutable-global` + `multi-value` + `sign-extension-ops` +
//! `reference-types` + `bulk-memory` + `tail-call` (integer/reference/memory
//! fragment; `f32`/`f64` instructions trap cleanly with `"floats not supported"`).

use k::Term;
use k::builtin::{Bool, Bytes, Int, Map, bytes, int, kequal, map, string};

use crate::core::Module;
use crate::semantics::elaborate::{
    ElaborateModule, IntBinOp, IntBinOpCtor, IntUnOp, IntUnOpCtor, MemLoadKind, MemLoadKindCtor,
    MemStoreKind, MemStoreKindCtor, NormDataCtor, NormDataList, NormDataListCtor, NormElemCtor,
    NormElemList, NormElemListCtor, NormExportCtor, NormExportList, NormExportListCtor,
    NormFuncCtor, NormFuncList, NormFuncListCtor, NormFuncType, NormFuncTypeCtor, NormGlobalCtor,
    NormGlobalList, NormGlobalListCtor, NormImport, NormImportCtor, NormImportList,
    NormImportListCtor, NormInstr, NormInstrCtor, NormInstrList, NormInstrListCtor, NormInstrs,
    NormInstrsCtor, NormMemCtor, NormMemList, NormMemListCtor, NormModule, NormModuleCtor,
    NormTableCtor, NormTableList, NormTableListCtor, NormValType, NormValTypeCtor, NormValTypeList,
    NormValTypeListCtor, NormValTypeListLen,
};
use crate::semantics::{
    AppendResultList, AppendValList, BindLocals, BoolToI32, Chop32, Chop64, DataInst, DataInstCtor,
    DropStackVals, ElemDestCtor, ElemInst, ElemInstCtor, ExecControl, ExecControlCtor,
    ExecStatusCtor, ExternVal, ExternValCtor, Fits32, Fits64, FuncInst, FuncInstCtor, GlobalInst,
    GlobalInstCtor, IntList, IntListCtor, MemInst, MemInstCtor, ModInst, ModInstCtor, PAGE_SIZE,
    POW31, POW63, PushValList, RegInst, RegInstCtor, ResultsToValList, Signed32, Signed64,
    TableInst, TableInstCtor, TakeStackVals, Val, ValCtor, ValList, ValListCtor, ValListGet,
    ValListLen, ValListToResults, ValStackCtor, WasmMachine,
};

// ---------------------------------------------------------------------------
// Core instantiation internal control items
// ---------------------------------------------------------------------------

#[k::constructors(sort = ExecControl, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CoreInstControl {
    /// Instantiate a `NormModule` with explicit core import instances (`mod_name -> core_inst_id`).
    /// When `use_named` is true (top-level WAST `(module ...)`), falls back to `namedinsts`.
    /// When `save_active` is true, updates `activeinst` (and `namedinsts` if module has `$id`).
    #[k::syntax("#instCoreMod({module}, {imports}, {use_named}, {save_active})")]
    InstCoreMod {
        module: NormModule,
        imports: Map<string::String, Int>,
        use_named: Bool,
        save_active: Bool,
    },
    #[k::syntax("#instImports({mod_id}, {imports}, {import_map}, {use_named}, {idx_f}, {idx_t}, {idx_m}, {idx_g})")]
    InstImports {
        mod_id: Int,
        imports: NormImportList,
        import_map: Map<string::String, Int>,
        use_named: Bool,
        idx_f: Int,
        idx_t: Int,
        idx_m: Int,
        idx_g: Int,
    },
    #[k::syntax("#instFuncs({mod_id}, {funcs}, {idx})")]
    InstFuncs {
        mod_id: Int,
        funcs: NormFuncList,
        idx: Int,
    },
    #[k::syntax("#instTables({mod_id}, {tables}, {idx})")]
    InstTables {
        mod_id: Int,
        tables: NormTableList,
        idx: Int,
    },
    #[k::syntax("#instMems({mod_id}, {mems}, {idx})")]
    InstMems {
        mod_id: Int,
        mems: NormMemList,
        idx: Int,
    },
    #[k::syntax("#instGlobals({mod_id}, {globals}, {idx})")]
    InstGlobals {
        mod_id: Int,
        globals: NormGlobalList,
        idx: Int,
    },
    #[k::syntax("#instExports({mod_id}, {exports})")]
    InstExports {
        mod_id: Int,
        exports: NormExportList,
    },
    #[k::syntax("#instElems({mod_id}, {elems}, {idx})")]
    InstElems {
        mod_id: Int,
        elems: NormElemList,
        idx: Int,
    },
    #[k::syntax("#instDatas({mod_id}, {datas}, {idx})")]
    InstDatas {
        mod_id: Int,
        datas: NormDataList,
        idx: Int,
    },
    #[k::syntax("#instFinish({mod_id}, {name}, {start}, {save_active}, {saved_mod})")]
    InstFinish {
        mod_id: Int,
        name: string::String,
        start: Int,
        save_active: Bool,
        saved_mod: Int,
    },
    /// Execute a normalized instruction sequence.
    #[k::syntax("#execInstrs({instrs})")]
    ExecInstrs { instrs: NormInstrs },
    /// Execute a single normalized instruction.
    #[k::syntax("#execInstr({instr})")]
    ExecInstr { instr: NormInstr },
}

#[k::constructors(sort = ExecControl, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CoreCallControl {
    #[k::syntax("#checkIndirectCall({val}, {expected_ty}, {is_tail})")]
    CheckIndirectCall {
        val: Val,
        expected_ty: NormFuncType,
        is_tail: Bool,
    },
    #[k::syntax("#enterCoreFunc({func})")]
    EnterCoreFunc { func: FuncInst },
    #[k::syntax("#enterTailWasmFunc({func}, {args})")]
    EnterTailWasmFunc { func: FuncInst, args: ValList },
}

// ---------------------------------------------------------------------------
// Integer arithmetic & bitwise helpers (Wasm 2.0 spec)
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn DefaultValForType(ty: Term<NormValType>) -> Term<Val>;

k::equations! {
    for DefaultValForType;
    use NormValTypeCtor::*;
    use ValCtor::*;

    dvft_i32: NI32() => ValI32(0);
    dvft_i64: NI64() => ValI64(0);
    dvft_fr:  NFuncRef() => ValFuncRef(-1);
    dvft_er:  NExternRef() => ValExternRef(-1);
    #[k::equation(owise)]
    dvft_oth: _ => ValI32(0);
}

#[k::function(total, internal)]
pub fn DefaultValsForTypes(tys: Term<NormValTypeList>) -> Term<ValList>;

k::equations! {
    for DefaultValsForTypes;
    use NormValTypeListCtor::*;
    dvfts_nil:  Nil() => ValListCtor::Nil();
    dvfts_cons: Cons(h, t) => ValListCtor::Cons(DefaultValForType(h), DefaultValsForTypes(t));
}

#[k::function(total, internal)]
pub fn ClzLoop(v: Term<Int>, bit: Term<Int>, count: Term<Int>) -> Term<Int> {
    if bit < 0 {
        count
    } else if int::bit_range(v, bit, 1) != 0 {
        count
    } else {
        ClzLoop(v, bit - 1, count + 1)
    }
}

#[k::function(total, internal)]
pub fn CtzLoop(v: Term<Int>, bit: Term<Int>, width: Term<Int>, count: Term<Int>) -> Term<Int> {
    if bit < 0 || bit >= width {
        count
    } else if int::bit_range(v, bit, 1) != 0 {
        count
    } else {
        CtzLoop(v, bit + 1, width, count + 1)
    }
}

#[k::function(total, internal)]
pub fn PopcntLoop(v: Term<Int>, bit: Term<Int>, width: Term<Int>, count: Term<Int>) -> Term<Int> {
    if bit < 0 || bit >= width {
        count
    } else {
        PopcntLoop(v, bit + 1, width, count + int::bit_range(v, bit, 1))
    }
}

#[k::function(total, internal)]
pub fn EvalI32UnOp(op: Term<IntUnOp>, v: Term<Int>) -> Term<Int>;

k::equations! {
    for EvalI32UnOp;
    use IntUnOpCtor::*;

    e32u_eqz:    (Eqz(), v) => BoolToI32(v == 0);
    e32u_clz:    (Clz(), v) => ClzLoop(v, 31, 0);
    e32u_ctz:    (Ctz(), v) => CtzLoop(v, 0, 32, 0);
    e32u_popcnt: (Popcnt(), v) => PopcntLoop(v, 0, 32, 0);
    e32u_e8s:    (Extend8S(), v) => Chop32(int::sign_extend_bit_range(v, 0, 8));
    e32u_e16s:   (Extend16S(), v) => Chop32(int::sign_extend_bit_range(v, 0, 16));
    #[k::equation(owise)]
    e32u_other:  (_, v) => v;
}

#[k::function(total, internal)]
pub fn EvalI64UnOp(op: Term<IntUnOp>, v: Term<Int>) -> Term<Val>;

k::equations! {
    for EvalI64UnOp;
    use IntUnOpCtor::*;
    use ValCtor::*;

    // Note: `i64.eqz` returns `i32`!
    e64u_eqz:    (Eqz(), v) => ValI32(BoolToI32(v == 0));
    e64u_clz:    (Clz(), v) => ValI64(ClzLoop(v, 63, 0));
    e64u_ctz:    (Ctz(), v) => ValI64(CtzLoop(v, 0, 64, 0));
    e64u_popcnt: (Popcnt(), v) => ValI64(PopcntLoop(v, 0, 64, 0));
    e64u_e8s:    (Extend8S(), v) => ValI64(Chop64(int::sign_extend_bit_range(v, 0, 8)));
    e64u_e16s:   (Extend16S(), v) => ValI64(Chop64(int::sign_extend_bit_range(v, 0, 16)));
    e64u_e32s:   (Extend32S(), v) => ValI64(Chop64(int::sign_extend_bit_range(v, 0, 32)));
}

#[k::function(total, internal)]
pub fn IsDivOrRemTrap32(op: Term<IntBinOp>, a: Term<Int>, b: Term<Int>) -> Term<Bool>;

k::equations! {
    for IsDivOrRemTrap32;
    use IntBinOpCtor::*;

    t32_divs: (DivS(), a, b) => b == 0 || (Signed32(a) == -POW31 && Signed32(b) == -1);
    t32_divu: (DivU(), _, b) => b == 0;
    t32_rems: (RemS(), _, b) => b == 0;
    t32_remu: (RemU(), _, b) => b == 0;
    #[k::equation(owise)]
    t32_no: (_, _, _) => false;
}

#[k::function(total, internal)]
pub fn IsDivOrRemTrap64(op: Term<IntBinOp>, a: Term<Int>, b: Term<Int>) -> Term<Bool>;

k::equations! {
    for IsDivOrRemTrap64;
    use IntBinOpCtor::*;

    t64_divs: (DivS(), a, b) => b == 0 || (Signed64(a) == -POW63 && Signed64(b) == -1);
    t64_divu: (DivU(), _, b) => b == 0;
    t64_rems: (RemS(), _, b) => b == 0;
    t64_remu: (RemU(), _, b) => b == 0;
    #[k::equation(owise)]
    t64_no: (_, _, _) => false;
}

#[k::function(total, internal)]
pub fn EvalI32BinOp(op: Term<IntBinOp>, a: Term<Int>, b: Term<Int>) -> Term<Int>;

k::equations! {
    for EvalI32BinOp;
    use IntBinOpCtor::*;

    e32_eq:   (Eq(), a, b) => BoolToI32(a == b);
    e32_ne:   (Ne(), a, b) => BoolToI32(a != b);
    e32_lts:  (LtS(), a, b) => BoolToI32(Signed32(a) < Signed32(b));
    e32_ltu:  (LtU(), a, b) => BoolToI32(a < b);
    e32_gts:  (GtS(), a, b) => BoolToI32(Signed32(a) > Signed32(b));
    e32_gtu:  (GtU(), a, b) => BoolToI32(a > b);
    e32_les:  (LeS(), a, b) => BoolToI32(Signed32(a) <= Signed32(b));
    e32_leu:  (LeU(), a, b) => BoolToI32(a <= b);
    e32_ges:  (GeS(), a, b) => BoolToI32(Signed32(a) >= Signed32(b));
    e32_geu:  (GeU(), a, b) => BoolToI32(a >= b);
    e32_add:  (Add(), a, b) => Chop32(a + b);
    e32_sub:  (Sub(), a, b) => Chop32(a - b);
    e32_mul:  (Mul(), a, b) => Chop32(a * b);
    #[k::requires(Signed32(b) != 0)]
    e32_divs: (DivS(), a, b) => Chop32(int::div(Signed32(a), Signed32(b)));
    #[k::requires(b != 0)]
    e32_divu: (DivU(), a, b) => int::div(a, b);
    #[k::requires(Signed32(b) != 0 && Signed32(a) == -POW31 && Signed32(b) == -1)]
    e32_rems_min: (RemS(), a, b) => 0;
    #[k::requires(Signed32(b) != 0 && !(Signed32(a) == -POW31 && Signed32(b) == -1))]
    e32_rems: (RemS(), a, b) => Chop32(int::rem(Signed32(a), Signed32(b)));
    #[k::requires(b != 0)]
    e32_remu: (RemU(), a, b) => int::rem(a, b);
    e32_and:  (And(), a, b) => int::bit_and(a, b);
    e32_or:   (Or(), a, b) => int::bit_or(a, b);
    e32_xor:  (Xor(), a, b) => int::bit_xor(a, b);
    e32_shl:  (Shl(), a, b) => Chop32(int::shift_left(a, int::rem_euclid(b, 32)));
    e32_shrs: (ShrS(), a, b) => Chop32(int::shift_right(Signed32(a), int::rem_euclid(b, 32)));
    e32_shru: (ShrU(), a, b) => int::shift_right(a, int::rem_euclid(b, 32));
    e32_rotl: (Rotl(), a, b) => Rotl32(a, int::rem_euclid(b, 32));
    e32_rotr: (Rotr(), a, b) => Rotr32(a, int::rem_euclid(b, 32));
    #[k::equation(owise)]
    e32_div_zero: (_, _, _) => 0;
}

#[k::function(total, internal)]
pub fn Rotl32(a: Term<Int>, k: Term<Int>) -> Term<Int> {
    if k <= 0 || k >= 32 {
        a
    } else {
        Chop32(int::bit_or(
            int::shift_left(a, k),
            int::shift_right(a, 32 - k),
        ))
    }
}

#[k::function(total, internal)]
pub fn Rotr32(a: Term<Int>, k: Term<Int>) -> Term<Int> {
    if k <= 0 || k >= 32 {
        a
    } else {
        Chop32(int::bit_or(
            int::shift_right(a, k),
            int::shift_left(a, 32 - k),
        ))
    }
}

#[k::function(total, internal)]
pub fn EvalI64BinOp(op: Term<IntBinOp>, a: Term<Int>, b: Term<Int>) -> Term<Val>;

k::equations! {
    for EvalI64BinOp;
    use IntBinOpCtor::*;
    use ValCtor::*;

    // Comparisons on i64 return i32!
    e64_eq:   (Eq(), a, b) => ValI32(BoolToI32(a == b));
    e64_ne:   (Ne(), a, b) => ValI32(BoolToI32(a != b));
    e64_lts:  (LtS(), a, b) => ValI32(BoolToI32(Signed64(a) < Signed64(b)));
    e64_ltu:  (LtU(), a, b) => ValI32(BoolToI32(a < b));
    e64_gts:  (GtS(), a, b) => ValI32(BoolToI32(Signed64(a) > Signed64(b)));
    e64_gtu:  (GtU(), a, b) => ValI32(BoolToI32(a > b));
    e64_les:  (LeS(), a, b) => ValI32(BoolToI32(Signed64(a) <= Signed64(b)));
    e64_leu:  (LeU(), a, b) => ValI32(BoolToI32(a <= b));
    e64_ges:  (GeS(), a, b) => ValI32(BoolToI32(Signed64(a) >= Signed64(b)));
    e64_geu:  (GeU(), a, b) => ValI32(BoolToI32(a >= b));
    e64_add:  (Add(), a, b) => ValI64(Chop64(a + b));
    e64_sub:  (Sub(), a, b) => ValI64(Chop64(a - b));
    e64_mul:  (Mul(), a, b) => ValI64(Chop64(a * b));
    #[k::requires(Signed64(b) != 0)]
    e64_divs: (DivS(), a, b) => ValI64(Chop64(int::div(Signed64(a), Signed64(b))));
    #[k::requires(b != 0)]
    e64_divu: (DivU(), a, b) => ValI64(int::div(a, b));
    #[k::requires(Signed64(b) != 0 && Signed64(a) == -POW63 && Signed64(b) == -1)]
    e64_rems_min: (RemS(), a, b) => ValI64(0);
    #[k::requires(Signed64(b) != 0 && !(Signed64(a) == -POW63 && Signed64(b) == -1))]
    e64_rems: (RemS(), a, b) => ValI64(Chop64(int::rem(Signed64(a), Signed64(b))));
    #[k::requires(b != 0)]
    e64_remu: (RemU(), a, b) => ValI64(int::rem(a, b));
    e64_and:  (And(), a, b) => ValI64(int::bit_and(a, b));
    e64_or:   (Or(), a, b) => ValI64(int::bit_or(a, b));
    e64_xor:  (Xor(), a, b) => ValI64(int::bit_xor(a, b));
    e64_shl:  (Shl(), a, b) => ValI64(Chop64(int::shift_left(a, int::rem_euclid(b, 64))));
    e64_shrs: (ShrS(), a, b) => ValI64(Chop64(int::shift_right(Signed64(a), int::rem_euclid(b, 64))));
    e64_shru: (ShrU(), a, b) => ValI64(int::shift_right(a, int::rem_euclid(b, 64)));
    e64_rotl: (Rotl(), a, b) => ValI64(Rotl64(a, int::rem_euclid(b, 64)));
    e64_rotr: (Rotr(), a, b) => ValI64(Rotr64(a, int::rem_euclid(b, 64)));
    #[k::equation(owise)]
    e64_div_zero: (_, _, _) => ValI64(0);
}

#[k::function(total, internal)]
pub fn Rotl64(a: Term<Int>, k: Term<Int>) -> Term<Int> {
    if k <= 0 || k >= 64 {
        a
    } else {
        Chop64(int::bit_or(
            int::shift_left(a, k),
            int::shift_right(a, 64 - k),
        ))
    }
}

#[k::function(total, internal)]
pub fn Rotr64(a: Term<Int>, k: Term<Int>) -> Term<Int> {
    if k <= 0 || k >= 64 {
        a
    } else {
        Chop64(int::bit_or(
            int::shift_right(a, k),
            int::shift_left(a, 64 - k),
        ))
    }
}

// ---------------------------------------------------------------------------
// Memory byte-width & little-endian load/store helpers
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn LoadWidth(kind: Term<MemLoadKind>) -> Term<Int>;

k::equations! {
    for LoadWidth;
    use MemLoadKindCtor::*;

    lw_1: I32() => 4;
    lw_2: I64() => 8;
    lw_3: I32_8S() => 1;
    lw_4: I32_8U() => 1;
    lw_5: I32_16S() => 2;
    lw_6: I32_16U() => 2;
    lw_7: I64_8S() => 1;
    lw_8: I64_8U() => 1;
    lw_9: I64_16S() => 2;
    lw_10: I64_16U() => 2;
    lw_11: I64_32S() => 4;
    lw_12: I64_32U() => 4;
    #[k::equation(owise)]
    lw_f: _ => 0;
}

#[k::function(total, internal)]
pub fn StoreWidth(kind: Term<MemStoreKind>) -> Term<Int>;

k::equations! {
    for StoreWidth;
    use MemStoreKindCtor::*;

    sw_1: I32() => 4;
    sw_2: I64() => 8;
    sw_3: I32_8() => 1;
    sw_4: I32_16() => 2;
    sw_5: I64_8() => 1;
    sw_6: I64_16() => 2;
    sw_7: I64_32() => 4;
    #[k::equation(owise)]
    sw_f: _ => 0;
}

#[k::function(total, internal)]
pub fn DecodeLoadedBytes(kind: Term<MemLoadKind>, slice: Term<Bytes>) -> Term<Val>;

k::equations! {
    for DecodeLoadedBytes;
    use MemLoadKindCtor::*;
    use ValCtor::*;

    dlb_i32:    (I32(), s) => ValI32(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    dlb_i64:    (I64(), s) => ValI64(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    dlb_i32_8s: (I32_8S(), s) => ValI32(Chop32(bytes::to_int(s, bytes::little_endian(), bytes::signed())));
    dlb_i32_8u: (I32_8U(), s) => ValI32(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    dlb_i32_16s: (I32_16S(), s) => ValI32(Chop32(bytes::to_int(s, bytes::little_endian(), bytes::signed())));
    dlb_i32_16u: (I32_16U(), s) => ValI32(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    dlb_i64_8s: (I64_8S(), s) => ValI64(Chop64(bytes::to_int(s, bytes::little_endian(), bytes::signed())));
    dlb_i64_8u: (I64_8U(), s) => ValI64(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    dlb_i64_16s: (I64_16S(), s) => ValI64(Chop64(bytes::to_int(s, bytes::little_endian(), bytes::signed())));
    dlb_i64_16u: (I64_16U(), s) => ValI64(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    dlb_i64_32s: (I64_32S(), s) => ValI64(Chop64(bytes::to_int(s, bytes::little_endian(), bytes::signed())));
    dlb_i64_32u: (I64_32U(), s) => ValI64(bytes::to_int(s, bytes::little_endian(), bytes::unsigned()));
    #[k::equation(owise)]
    dlb_other: (_, _) => ValI32(0);
}

#[k::function(total, internal)]
pub fn EncodeStoredBytes(kind: Term<MemStoreKind>, v: Term<Val>) -> Term<Bytes>;

k::equations! {
    for EncodeStoredBytes;
    use MemStoreKindCtor::*;
    use ValCtor::*;

    esb_i32:    (I32(), ValI32(x)) => bytes::from_int(4, x, bytes::little_endian());
    esb_i64:    (I64(), ValI64(x)) => bytes::from_int(8, x, bytes::little_endian());
    esb_i32_8:  (I32_8(), ValI32(x)) => bytes::from_int(1, int::rem_euclid(x, 256), bytes::little_endian());
    esb_i32_16: (I32_16(), ValI32(x)) => bytes::from_int(2, int::rem_euclid(x, 65536), bytes::little_endian());
    esb_i64_8:  (I64_8(), ValI64(x)) => bytes::from_int(1, int::rem_euclid(x, 256), bytes::little_endian());
    esb_i64_16: (I64_16(), ValI64(x)) => bytes::from_int(2, int::rem_euclid(x, 65536), bytes::little_endian());
    esb_i64_32: (I64_32(), ValI64(x)) => bytes::from_int(4, Chop32(x), bytes::little_endian());
    #[k::equation(owise)]
    esb_other:  (_, _) => bytes::empty();
}

// ---------------------------------------------------------------------------
// Table helpers (fill, init, copy) & br_table lookup
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn FillTableElems(
    elems: Term<Map<Int, Val>>,
    idx: Term<Int>,
    n: Term<Int>,
    val: Term<Val>,
) -> Term<Map<Int, Val>> {
    if n <= 0 {
        elems
    } else {
        FillTableElems(map::update(elems, idx, val), idx + 1, n - 1, val)
    }
}

#[k::function(total, internal)]
pub fn InitTableFromValList(
    elems: Term<Map<Int, Val>>,
    dst: Term<Int>,
    src: Term<Int>,
    n: Term<Int>,
    src_vals: Term<ValList>,
) -> Term<Map<Int, Val>> {
    if n <= 0 {
        elems
    } else {
        InitTableFromValList(
            map::update(elems, dst, ValListGet(src_vals, src)),
            dst + 1,
            src + 1,
            n - 1,
            src_vals,
        )
    }
}

#[k::function(total, internal)]
pub fn TableElemAt(elems: Term<Map<Int, Val>>, idx: Term<Int>, null_val: Term<Val>) -> Term<Val>;

k::equations! {
    for TableElemAt;

    #[k::requires(map::in_keys(idx, elems) && k::is!(Val, map::get(elems, idx)))]
    tea_hit: (elems, idx, _) => map::get(elems, idx);

    #[k::equation(owise)]
    tea_null: (_, _, null_val) => null_val;
}

#[k::function(total, internal)]
pub fn CopyTableElemsFwd(
    dst_elems: Term<Map<Int, Val>>,
    src_elems: Term<Map<Int, Val>>,
    src_null: Term<Val>,
    d: Term<Int>,
    s: Term<Int>,
    n: Term<Int>,
) -> Term<Map<Int, Val>> {
    if n <= 0 {
        dst_elems
    } else {
        CopyTableElemsFwd(
            map::update(dst_elems, d, TableElemAt(src_elems, s, src_null)),
            src_elems,
            src_null,
            d + 1,
            s + 1,
            n - 1,
        )
    }
}

#[k::function(total, internal)]
pub fn CopyTableElems(
    dst_elems: Term<Map<Int, Val>>,
    src_elems: Term<Map<Int, Val>>,
    src_null: Term<Val>,
    d: Term<Int>,
    s: Term<Int>,
    n: Term<Int>,
) -> Term<Map<Int, Val>> {
    CopyTableElemsFwd(dst_elems, src_elems, src_null, d, s, n)
}

#[k::function(total, internal)]
pub fn LookupBrTable(targets: Term<IntList>, default: Term<Int>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for LookupBrTable;
    use IntListCtor::*;

    lbt_nil:  (Nil(), def, _) => def;
    #[k::requires(idx == 0)]
    lbt_zero: (Cons(h, _), _, idx) => h;
    #[k::requires(idx > 0)]
    lbt_next: (Cons(_, t), def, idx) => LookupBrTable(t, def, idx - 1);
    #[k::equation(owise)]
    lbt_neg:  (_, def, _) => def;
}

// ---------------------------------------------------------------------------
// Module instance lookup helpers
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn ModFuncAddr(m: Term<ModInst>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for ModFuncAddr;
    #[k::requires(map::in_keys(idx, fs) && k::is!(Int, map::get(fs, idx)))]
    mfa_hit: (ModInstCtor::ModInst(_, fs, _, _, _, _, _, _), idx) => map::get(fs, idx);
    #[k::equation(owise)]
    mfa_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn ModTableAddr(m: Term<ModInst>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for ModTableAddr;
    #[k::requires(map::in_keys(idx, ts) && k::is!(Int, map::get(ts, idx)))]
    mta_hit: (ModInstCtor::ModInst(_, _, ts, _, _, _, _, _), idx) => map::get(ts, idx);
    #[k::equation(owise)]
    mta_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn ModMemAddr(m: Term<ModInst>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for ModMemAddr;
    #[k::requires(map::in_keys(idx, ms) && k::is!(Int, map::get(ms, idx)))]
    mma_hit: (ModInstCtor::ModInst(_, _, _, ms, _, _, _, _), idx) => map::get(ms, idx);
    #[k::equation(owise)]
    mma_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn ModGlobalAddr(m: Term<ModInst>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for ModGlobalAddr;
    #[k::requires(map::in_keys(idx, gs) && k::is!(Int, map::get(gs, idx)))]
    mga_hit: (ModInstCtor::ModInst(_, _, _, _, gs, _, _, _), idx) => map::get(gs, idx);
    #[k::equation(owise)]
    mga_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn ModElemAddr(m: Term<ModInst>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for ModElemAddr;
    #[k::requires(map::in_keys(idx, es) && k::is!(Int, map::get(es, idx)))]
    mea_hit: (ModInstCtor::ModInst(_, _, _, _, _, es, _, _), idx) => map::get(es, idx);
    #[k::equation(owise)]
    mea_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn ModDataAddr(m: Term<ModInst>, idx: Term<Int>) -> Term<Int>;

k::equations! {
    for ModDataAddr;
    #[k::requires(map::in_keys(idx, ds) && k::is!(Int, map::get(ds, idx)))]
    mda_hit: (ModInstCtor::ModInst(_, _, _, _, _, _, ds, _), idx) => map::get(ds, idx);
    #[k::equation(owise)]
    mda_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn ModFuncType(m: Term<ModInst>, idx: Term<Int>) -> Term<NormFuncType>;

k::equations! {
    for ModFuncType;
    #[k::requires(map::in_keys(idx, tys) && k::is!(NormFuncType, map::get(tys, idx)))]
    mft_hit: (ModInstCtor::ModInst(tys, _, _, _, _, _, _, _), idx) => map::get(tys, idx);
    #[k::equation(owise)]
    mft_miss: (_, _) => NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil());
}

#[k::function(total, internal)]
pub fn FuncTypeParams(ft: Term<NormFuncType>) -> Term<NormValTypeList>;

k::equations! {
    for FuncTypeParams;
    ftps: NormFuncTypeCtor::FuncType(ps, _) => ps;
}

#[k::function(total, internal)]
pub fn FuncTypeResults(ft: Term<NormFuncType>) -> Term<NormValTypeList>;

k::equations! {
    for FuncTypeResults;
    ftrs: NormFuncTypeCtor::FuncType(_, rs) => rs;
}

#[k::function(total, internal)]
pub fn FuncTypeParamCount(ft: Term<NormFuncType>) -> Term<Int>;

k::equations! {
    for FuncTypeParamCount;
    ftpc: NormFuncTypeCtor::FuncType(ps, _) => NormValTypeListLen(ps);
}

#[k::function(total, internal)]
pub fn FuncTypeResultCount(ft: Term<NormFuncType>) -> Term<Int>;

k::equations! {
    for FuncTypeResultCount;
    ftrc: NormFuncTypeCtor::FuncType(_, rs) => NormValTypeListLen(rs);
}

// Preserve the spelling's mathematical value until the entire normalized
// module has been checked. An invalid constant in dead code is still invalid.
#[k::function(total, internal)]
pub fn ModuleConstantsFit(
    funcs: Term<NormFuncList>,
    globals: Term<NormGlobalList>,
    elems: Term<NormElemList>,
    data: Term<NormDataList>,
) -> Term<Bool> {
    FunctionConstantsFit(funcs)
        && GlobalConstantsFit(globals)
        && ElementConstantsFit(elems)
        && DataConstantsFit(data)
}

#[k::function(total, internal)]
pub fn InstructionConstantFits(instruction: Term<NormInstr>) -> Term<Bool>;

k::equations! {
    for InstructionConstantFits;
    use NormInstrCtor::*;
    const32: NI32Const(v) => Fits32(v);
    const64: NI64Const(v) => Fits64(v);
    block_constants: NBlock(_, _, body) => ConstantsFit(body);
    loop_constants: NLoop(_, _, body) => ConstantsFit(body);
    if_constants: NIf(_, _, a, b) => ConstantsFit(a) && ConstantsFit(b);
    #[k::equation(owise)]
    other_instruction: _ => true;
}

#[k::function(total, internal)]
pub fn ConstantsFit(items: Term<NormInstrs>) -> Term<Bool>;

k::equations! {
    for ConstantsFit;
    use NormInstrsCtor::*;
    norminstrs_end: Nil() => true;
    norminstrs_next: Cons(instruction, rest) => InstructionConstantFits(instruction) && ConstantsFit(rest);

}

#[k::function(total, internal)]
pub fn FunctionConstantsFit(items: Term<NormFuncList>) -> Term<Bool>;

k::equations! {
    for FunctionConstantsFit;
    use NormFuncListCtor::*;
    normfunclist_end: Nil() => true;
    normfunclist_next: Cons(NormFuncCtor::Func(_, _, body), rest) => ConstantsFit(body) && FunctionConstantsFit(rest);

}

#[k::function(total, internal)]
pub fn GlobalConstantsFit(items: Term<NormGlobalList>) -> Term<Bool>;

k::equations! {
    for GlobalConstantsFit;
    use NormGlobalListCtor::*;
    normgloballist_end: Nil() => true;
    normgloballist_next: Cons(NormGlobalCtor::Global(_, _, body), rest) => ConstantsFit(body) && GlobalConstantsFit(rest);

}

#[k::function(total, internal)]
pub fn ElementBodiesFit(items: Term<NormInstrList>) -> Term<Bool>;

k::equations! {
    for ElementBodiesFit;
    use NormInstrListCtor::*;
    norminstrlist_end: Nil() => true;
    norminstrlist_next: Cons(body, rest) => ConstantsFit(body) && ElementBodiesFit(rest);

}

#[k::function(total, internal)]
pub fn ElementConstantsFit(items: Term<NormElemList>) -> Term<Bool>;

k::equations! {
    for ElementConstantsFit;
    use NormElemListCtor::*;
    normelemlist_end: Nil() => true;
    normelemlist_next: Cons(NormElemCtor::Active(_, offset, items), rest) => ConstantsFit(offset) && ElementBodiesFit(items) && ElementConstantsFit(rest);
    passive_elements: Cons(NormElemCtor::Passive(items), rest) => ElementBodiesFit(items) && ElementConstantsFit(rest);
    declarative_elements: Cons(NormElemCtor::Declarative(), rest) => ElementConstantsFit(rest);
}

#[k::function(total, internal)]
pub fn DataConstantsFit(items: Term<NormDataList>) -> Term<Bool>;

k::equations! {
    for DataConstantsFit;
    use NormDataListCtor::*;
    normdatalist_end: Nil() => true;
    normdatalist_next: Cons(NormDataCtor::Active(_, offset, _), rest) => ConstantsFit(offset) && DataConstantsFit(rest);
    passive_data: Cons(NormDataCtor::Passive(_), rest) => DataConstantsFit(rest);
}

#[k::function(total, internal)]
pub fn FunctionTypesExist(
    funcs: Term<NormFuncList>,
    types: Term<Map<Int, NormFuncType>>,
) -> Term<Bool>;

k::equations! {
    for FunctionTypesExist;
    functions_checked: (NormFuncListCtor::Nil(), _) => true;
    check_function_type: (NormFuncListCtor::Cons(NormFuncCtor::Func(idx, _, _), rest), types) =>
        map::in_keys(idx, types) && FunctionTypesExist(rest, types);
}

// Strict linking checks the external kind before projecting a store address.
// Limits use the current size and the declared maximum (-1 is unbounded).
#[k::function(total, internal)]
pub fn ImportLimitsMatch(
    size: Term<Int>,
    max: Term<Int>,
    lo: Term<Int>,
    hi: Term<Int>,
) -> Term<Bool> {
    size >= lo && (hi < 0 || (max >= 0 && max <= hi))
}

#[k::function(total, internal)]
pub fn ImportValueMatches(ty: Term<NormValType>, value: Term<Val>) -> Term<Bool>;

k::equations! {
    for ImportValueMatches;
    use NormValTypeCtor::*;
    use ValCtor::*;
    import_i32: (NI32(), ValI32(_)) => true;
    import_i64: (NI64(), ValI64(_)) => true;
    import_funcref: (NFuncRef(), ValFuncRef(_)) => true;
    import_externref: (NExternRef(), ValExternRef(_)) => true;
    #[k::equation(owise)]
    incompatible_value: (_, _) => false;
}

#[k::function(total, internal)]
pub fn ImportMatches(
    import: Term<NormImport>,
    external: Term<ExternVal>,
    types: Term<Map<Int, NormFuncType>>,
    funcs: Term<Map<Int, FuncInst>>,
    tables: Term<Map<Int, TableInst>>,
    mems: Term<Map<Int, MemInst>>,
    globals: Term<Map<Int, GlobalInst>>,
) -> Term<Bool>;

k::equations! {
    for ImportMatches;
    use NormImportCtor::*;
    use ExternValCtor::*;
    #[k::requires(map::in_keys(idx, types) && k::is!(NormFuncType, map::get(types, idx))
        && map::in_keys(addr, fs) && k::is!(FuncInst, map::get(fs, addr)))]
    import_func: (Func(_, _, idx), ExtFunc(addr), types, fs, _, _, _) =>
        kequal::eq(map::get(types, idx), FuncInstType(map::get(fs, addr)));
    #[k::requires(map::in_keys(addr, ts) && k::is!(TableInst, map::get(ts, addr)))]
    import_table: (Table(_, _, lo, hi, ty), ExtTable(addr), _, _, ts, _, _) =>
        TableImportMatches(map::get(ts, addr), lo, hi, ty);
    #[k::requires(map::in_keys(addr, ms) && k::is!(MemInst, map::get(ms, addr)))]
    import_memory: (Mem(_, _, lo, hi), ExtMem(addr), _, _, _, ms, _) =>
        MemoryImportMatches(map::get(ms, addr), lo, hi);
    #[k::requires(map::in_keys(addr, gs) && k::is!(GlobalInst, map::get(gs, addr)))]
    import_global: (Global(_, _, mutable, ty), ExtGlobal(addr), _, _, _, _, gs) =>
        GlobalImportMatches(map::get(gs, addr), mutable, ty);
    #[k::equation(owise)]
    incompatible_kind: (_, _, _, _, _, _, _) => false;
}

#[k::function(total, internal)]
pub fn TableImportMatches(
    table: Term<TableInst>,
    lo: Term<Int>,
    hi: Term<Int>,
    ty: Term<NormValType>,
) -> Term<Bool>;

k::equations! {
    for TableImportMatches;
    table_limits: (TableInstCtor::TableInst(max, size, null, _), lo, hi, ty) =>
        ImportLimitsMatch(size, max, lo, hi) && ImportValueMatches(ty, null);
}

#[k::function(total, internal)]
pub fn MemoryImportMatches(memory: Term<MemInst>, lo: Term<Int>, hi: Term<Int>) -> Term<Bool>;

k::equations! {
    for MemoryImportMatches;
    memory_limits: (MemInstCtor::MemInst(max, size, _), lo, hi) =>
        ImportLimitsMatch(size, max, lo, hi);
}

#[k::function(total, internal)]
pub fn GlobalImportMatches(
    global: Term<GlobalInst>,
    mutable: Term<Bool>,
    ty: Term<NormValType>,
) -> Term<Bool>;

k::equations! {
    for GlobalImportMatches;
    global_type: (GlobalInstCtor::GlobalInst(actual, value), mutable, ty) =>
        kequal::eq(actual, mutable) && ImportValueMatches(ty, value);
}

#[k::function(total, internal)]
pub fn CoreImportsMatch(
    imports: Term<NormImportList>,
    bindings: Term<Map<string::String, Int>>,
    use_named: Term<Bool>,
    named: Term<Map<string::String, RegInst>>,
    mods: Term<Map<Int, ModInst>>,
    types: Term<Map<Int, NormFuncType>>,
    funcs: Term<Map<Int, FuncInst>>,
    tables: Term<Map<Int, TableInst>>,
    mems: Term<Map<Int, MemInst>>,
    globals: Term<Map<Int, GlobalInst>>,
) -> Term<Bool>;

k::equations! {
    for CoreImportsMatch;
    use NormImportCtor::*;
    use NormImportListCtor::*;
    no_imports: (Nil(), _, _, _, _, _, _, _, _, _) => true;
    check_func: (Cons(item @ Func(module, name, _), rest), bindings, use_named, named, mods, types, fs, ts, ms, gs) =>
        ImportMatches(item, LookupModExport(LookupImportModId(module, bindings, use_named, named), name, mods), types, fs, ts, ms, gs) &&
        CoreImportsMatch(rest, bindings, use_named, named, mods, types, fs, ts, ms, gs);
    check_table: (Cons(item @ Table(module, name, _, _, _), rest), bindings, use_named, named, mods, types, fs, ts, ms, gs) =>
        ImportMatches(item, LookupModExport(LookupImportModId(module, bindings, use_named, named), name, mods), types, fs, ts, ms, gs) &&
        CoreImportsMatch(rest, bindings, use_named, named, mods, types, fs, ts, ms, gs);
    check_mem: (Cons(item @ Mem(module, name, _, _), rest), bindings, use_named, named, mods, types, fs, ts, ms, gs) =>
        ImportMatches(item, LookupModExport(LookupImportModId(module, bindings, use_named, named), name, mods), types, fs, ts, ms, gs) &&
        CoreImportsMatch(rest, bindings, use_named, named, mods, types, fs, ts, ms, gs);
    check_global: (Cons(item @ Global(module, name, _, _), rest), bindings, use_named, named, mods, types, fs, ts, ms, gs) =>
        ImportMatches(item, LookupModExport(LookupImportModId(module, bindings, use_named, named), name, mods), types, fs, ts, ms, gs) &&
        CoreImportsMatch(rest, bindings, use_named, named, mods, types, fs, ts, ms, gs);
}

#[k::function(total, internal)]
pub fn LookupImportModId(
    mod_name: Term<string::String>,
    import_map: Term<Map<string::String, Int>>,
    use_named: Term<Bool>,
    named: Term<Map<string::String, RegInst>>,
) -> Term<Int>;

k::equations! {
    for LookupImportModId;

    lim_explicit: (m, map![m -> addr, ..], _, _) => addr;

    #[k::requires(!map::in_keys(m, imp))]
    lim_named: (m, imp, true, map![m -> registered, ..]) => RegInstToCoreAddr(registered);

    #[k::equation(owise)]
    lim_none: (_, _, _, _) => -1;
}

#[k::function(total, internal)]
pub fn RegInstToCoreAddr(r: Term<RegInst>) -> Term<Int>;

k::equations! {
    for RegInstToCoreAddr;
    ritca_core: RegInstCtor::RegCore(addr) => addr;
    #[k::equation(owise)]
    ritca_other: _ => -1;
}

#[k::function(total, internal)]
pub fn LookupModExport(
    mod_id: Term<Int>,
    export_name: Term<string::String>,
    mods: Term<Map<Int, ModInst>>,
) -> Term<ExternVal>;

k::equations! {
    for LookupModExport;

    #[k::requires(map::in_keys(mid, mods) && k::is!(ModInst, map::get(mods, mid)))]
    lme_mod: (mid, name, mods) => LookupExportInModInst(name, map::get(mods, mid));

    #[k::equation(owise)]
    lme_miss: (_, _, _) => ExternValCtor::ExtFunc(-1);
}

#[k::function(total, internal)]
pub fn LookupExportInModInst(name: Term<string::String>, m: Term<ModInst>) -> Term<ExternVal>;

k::equations! {
    for LookupExportInModInst;

    #[k::requires(map::in_keys(name, exps) && k::is!(ExternVal, map::get(exps, name)))]
    leimi_hit: (name, ModInstCtor::ModInst(_, _, _, _, _, _, _, exps)) => map::get(exps, name);

    #[k::equation(owise)]
    leimi_miss: (_, _) => ExternValCtor::ExtFunc(-1);
}

#[k::function(total, internal)]
pub fn ModInstAddFunc(m: Term<ModInst>, idx: Term<Int>, addr: Term<Int>) -> Term<ModInst>;

k::equations! {
    for ModInstAddFunc;
    miaf: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), idx, addr) =>
        ModInstCtor::ModInst(tys, map::update(fs, idx, addr), ts, ms, gs, es, ds, exps);
}

#[k::function(total, internal)]
pub fn ModInstAddTable(m: Term<ModInst>, idx: Term<Int>, addr: Term<Int>) -> Term<ModInst>;

k::equations! {
    for ModInstAddTable;
    miat: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), idx, addr) =>
        ModInstCtor::ModInst(tys, fs, map::update(ts, idx, addr), ms, gs, es, ds, exps);
}

#[k::function(total, internal)]
pub fn ModInstAddMem(m: Term<ModInst>, idx: Term<Int>, addr: Term<Int>) -> Term<ModInst>;

k::equations! {
    for ModInstAddMem;
    miam: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), idx, addr) =>
        ModInstCtor::ModInst(tys, fs, ts, map::update(ms, idx, addr), gs, es, ds, exps);
}

#[k::function(total, internal)]
pub fn ModInstAddGlobal(m: Term<ModInst>, idx: Term<Int>, addr: Term<Int>) -> Term<ModInst>;

k::equations! {
    for ModInstAddGlobal;
    miag: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), idx, addr) =>
        ModInstCtor::ModInst(tys, fs, ts, ms, map::update(gs, idx, addr), es, ds, exps);
}

#[k::function(total, internal)]
pub fn ModInstAddElem(m: Term<ModInst>, idx: Term<Int>, addr: Term<Int>) -> Term<ModInst>;

k::equations! {
    for ModInstAddElem;
    miae: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), idx, addr) =>
        ModInstCtor::ModInst(tys, fs, ts, ms, gs, map::update(es, idx, addr), ds, exps);
}

#[k::function(total, internal)]
pub fn ModInstAddData(m: Term<ModInst>, idx: Term<Int>, addr: Term<Int>) -> Term<ModInst>;

k::equations! {
    for ModInstAddData;
    miad: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), idx, addr) =>
        ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, map::update(ds, idx, addr), exps);
}

#[k::function(total, internal)]
pub fn ModInstAddExport(
    m: Term<ModInst>,
    name: Term<string::String>,
    ext: Term<ExternVal>,
) -> Term<ModInst>;

k::equations! {
    for ModInstAddExport;
    miax: (ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, exps), name, ext) =>
        ModInstCtor::ModInst(tys, fs, ts, ms, gs, es, ds, map::update(exps, name, ext));
}

#[k::function(total, internal)]
pub fn MakeExternValFromMod(m: Term<ModInst>, kind: Term<Int>, idx: Term<Int>) -> Term<ExternVal> {
    if kind == 0 {
        ExternValCtor::ExtFunc(ModFuncAddr(m, idx))
    } else if kind == 1 {
        ExternValCtor::ExtTable(ModTableAddr(m, idx))
    } else if kind == 2 {
        ExternValCtor::ExtMem(ModMemAddr(m, idx))
    } else {
        ExternValCtor::ExtGlobal(ModGlobalAddr(m, idx))
    }
}

#[k::function(total, internal)]
pub fn ExternValAddr(ext: Term<ExternVal>) -> Term<Int>;

k::equations! {
    for ExternValAddr;
    use ExternValCtor::*;
    eva_f: ExtFunc(a) => a;
    eva_t: ExtTable(a) => a;
    eva_m: ExtMem(a) => a;
    eva_g: ExtGlobal(a) => a;
}

// ---------------------------------------------------------------------------
// Core Wasm Module Instantiation Rules
// ---------------------------------------------------------------------------

k::rules! {
    for WasmMachine;
    use CoreCallControl::*;
    use CoreInstControl::*;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;

    // Top-level concrete `(module ...)` command: elaborate and instantiate!
    exec_top_module: {
        k: [m, ..],
        status: Running(),
    } => {
        k: [InstCoreMod(ElaborateModule(m), map::empty(), true, true), ..],
        status: Running(),
    } where m: Module;

    #[k::requires(!ModuleConstantsFit(fns, glbs, elms, dats))]
    invalid_module_literal: {
        k: [InstCoreMod(NormModuleCtor::Module(_, _, _, fns, _, _, glbs, _, _, elms, dats), _, _, _), ..],
        status: Running(),
    } => {
        k: [..], status: Trapped("integer literal out of range"),
    };

    #[k::requires(ModuleConstantsFit(fns, glbs, elms, dats) && !FunctionTypesExist(fns, types))]
    missing_function_type: {
        k: [InstCoreMod(NormModuleCtor::Module(_, types, _, fns, _, _, glbs, _, _, elms, dats), _, _, _), ..],
        status: Running(),
    } => {
        k: [..], status: Trapped("unknown function type"),
    };

    // Refuse before allocating any module slots or executing a start function.
    #[k::requires(ModuleConstantsFit(fns, glbs, elms, dats) && FunctionTypesExist(fns, types) && !(stubs || CoreImportsMatch(imps, imp_map, use_named, named, ms, types, fs, ts, memories, gs)))]
    incompatible_import: {
        k: [InstCoreMod(NormModuleCtor::Module(_, types, imps, fns, _, _, glbs, _, _, elms, dats), imp_map, use_named, _), ..],
        allow_stubs: stubs, namedinsts: named, mods: ms,
        funcs: fs, tables: ts, mems: memories, globals: gs, status: Running(),
    } => {
        k: [Trap("missing or incompatible core import"), ..],
    };

    // Allocate a new ModInst slot and sequence instantiation passes.
    #[k::requires(ModuleConstantsFit(fns, glbs, elms, dats) && FunctionTypesExist(fns, types) && (stubs || CoreImportsMatch(imps, imp_map, use_named, named, ms, types, fs, ts, memories, gs)))]
    inst_core_mod_start: {
        k: [InstCoreMod(NormModuleCtor::Module(name, types, imps, fns, tbls, mems, glbs, exps, start, elms, dats), imp_map, use_named, save_active), ..],
        curmod: saved_mod,
        allow_stubs: stubs, namedinsts: named,
        funcs: fs, tables: ts, mems: memories, globals: gs,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            InstImports(addr, imps, imp_map, use_named, 0, 0, 0, 0),
            InstFuncs(addr, fns, -1),
            InstTables(addr, tbls, -1),
            InstMems(addr, mems, -1),
            InstGlobals(addr, glbs, -1),
            InstExports(addr, exps),
            InstElems(addr, elms, 0),
            InstDatas(addr, dats, 0),
            InstFinish(addr, name, start, save_active, saved_mod),
            ..
        ],
        curmod: addr,
        mods: map::update(
            ms,
            addr,
            ModInstCtor::ModInst(types, map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty()),
        ),
        nextaddr: addr + 1,
        status: Running(),
    };

    // Pass: Imports
    inst_imports_done: {
        k: [
            InstImports(mid, NormImportListCtor::Nil(), _, _, ifn, itb, imm, igl),
            InstFuncs(mid, fns, -1),
            InstTables(mid, tbls, -1),
            InstMems(mid, mems, -1),
            InstGlobals(mid, glbs, -1),
            ..
        ],
        status: Running(),
    } => {
        k: [
            InstFuncs(mid, fns, ifn),
            InstTables(mid, tbls, itb),
            InstMems(mid, mems, imm),
            InstGlobals(mid, glbs, igl),
            ..
        ],
        status: Running(),
    };

    // Func import: resolved from registered/explicit instance
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && LookupImportModId(mname, imap, use_named, named) >= 0
        && ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) >= 0
    )]
    inst_import_func_resolved: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Func(mname, ename, _), rest), imap, use_named, ifn, itb, imm, igl), ..],
        mods: ms,
        namedinsts: named,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn + 1, itb, imm, igl), ..],
        mods: map::update(
            ms,
            mid,
            ModInstAddFunc(
                map::get(ms, mid),
                ifn,
                ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)),
            ),
        ),
        namedinsts: named,
        status: Running(),
    };

    // Func import: unresolved external import -> allocate lazy trap-on-call stub
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && (LookupImportModId(mname, imap, use_named, named) < 0
            || ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) < 0)
    )]
    #[k::rule(owise)]
    inst_import_func_stub: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Func(mname, ename, ty_idx), rest), imap, use_named, ifn, itb, imm, igl), ..],
        funcs: fs,
        mods: ms,
        namedinsts: named,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn + 1, itb, imm, igl), ..],
        funcs: map::update(fs, addr, FuncInstCtor::UnresolvedFunc(mname, ename, ModFuncType(map::get(ms, mid), ty_idx))),
        mods: map::update(ms, mid, ModInstAddFunc(map::get(ms, mid), ifn, addr)),
        namedinsts: named,
        nextaddr: addr + 1,
        status: Running(),
    };

    // Table import: resolved
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && LookupImportModId(mname, imap, use_named, named) >= 0
        && ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) >= 0
    )]
    inst_import_table_resolved: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Table(mname, ename, _, _, _), rest), imap, use_named, ifn, itb, imm, igl), ..],
        mods: ms,
        namedinsts: named,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn, itb + 1, imm, igl), ..],
        mods: map::update(
            ms,
            mid,
            ModInstAddTable(
                map::get(ms, mid),
                itb,
                ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)),
            ),
        ),
        namedinsts: named,
        status: Running(),
    };

    // Table import: unresolved stub
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && (LookupImportModId(mname, imap, use_named, named) < 0
            || ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) < 0)
    )]
    #[k::rule(owise)]
    inst_import_table_stub: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Table(mname, ename, lo, hi, rt), rest), imap, use_named, ifn, itb, imm, igl), ..],
        tables: ts,
        mods: ms,
        namedinsts: named,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn, itb + 1, imm, igl), ..],
        tables: map::update(ts, addr, TableInstCtor::TableInst(hi, lo, DefaultValForType(rt), map::empty())),
        mods: map::update(ms, mid, ModInstAddTable(map::get(ms, mid), itb, addr)),
        namedinsts: named,
        nextaddr: addr + 1,
        status: Running(),
    };

    // Mem import: resolved
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && LookupImportModId(mname, imap, use_named, named) >= 0
        && ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) >= 0
    )]
    inst_import_mem_resolved: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Mem(mname, ename, _, _), rest), imap, use_named, ifn, itb, imm, igl), ..],
        mods: ms,
        namedinsts: named,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn, itb, imm + 1, igl), ..],
        mods: map::update(
            ms,
            mid,
            ModInstAddMem(
                map::get(ms, mid),
                imm,
                ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)),
            ),
        ),
        namedinsts: named,
        status: Running(),
    };

    // Mem import: unresolved stub
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && (LookupImportModId(mname, imap, use_named, named) < 0
            || ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) < 0)
    )]
    #[k::rule(owise)]
    inst_import_mem_stub: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Mem(mname, ename, lo, hi), rest), imap, use_named, ifn, itb, imm, igl), ..],
        mems: mems,
        mods: ms,
        namedinsts: named,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn, itb, imm + 1, igl), ..],
        mems: map::update(mems, addr, MemInstCtor::MemInst(hi, lo, bytes::pad_right(bytes::empty(), lo * PAGE_SIZE, 0))),
        mods: map::update(ms, mid, ModInstAddMem(map::get(ms, mid), imm, addr)),
        namedinsts: named,
        nextaddr: addr + 1,
        status: Running(),
    };

    // Global import: resolved
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && LookupImportModId(mname, imap, use_named, named) >= 0
        && ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) >= 0
    )]
    inst_import_global_resolved: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Global(mname, ename, _, _), rest), imap, use_named, ifn, itb, imm, igl), ..],
        mods: ms,
        namedinsts: named,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn, itb, imm, igl + 1), ..],
        mods: map::update(
            ms,
            mid,
            ModInstAddGlobal(
                map::get(ms, mid),
                igl,
                ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)),
            ),
        ),
        namedinsts: named,
        status: Running(),
    };

    // Global import: unresolved stub
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && (LookupImportModId(mname, imap, use_named, named) < 0
            || ExternValAddr(LookupModExport(LookupImportModId(mname, imap, use_named, named), ename, ms)) < 0)
    )]
    #[k::rule(owise)]
    inst_import_global_stub: {
        k: [InstImports(mid, NormImportListCtor::Cons(NormImportCtor::Global(mname, ename, mut_, ty), rest), imap, use_named, ifn, itb, imm, igl), ..],
        globals: gs,
        mods: ms,
        namedinsts: named,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstImports(mid, rest, imap, use_named, ifn, itb, imm, igl + 1), ..],
        globals: map::update(gs, addr, GlobalInstCtor::GlobalInst(mut_, DefaultValForType(ty))),
        mods: map::update(ms, mid, ModInstAddGlobal(map::get(ms, mid), igl, addr)),
        namedinsts: named,
        nextaddr: addr + 1,
        status: Running(),
    };

    // Pass: Defined Functions
    inst_funcs_done: {
        k: [InstFuncs(_, NormFuncListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(idx >= 0 && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_funcs_step: {
        k: [InstFuncs(mid, NormFuncListCtor::Cons(NormFuncCtor::Func(ty_idx, local_tys, body), rest), idx), ..],
        funcs: fs,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstFuncs(mid, rest, idx + 1), ..],
        funcs: map::update(
            fs,
            addr,
            FuncInstCtor::WasmFunc(
                mid,
                ModFuncType(map::get(ms, mid), ty_idx),
                DefaultValsForTypes(local_tys),
                body,
            ),
        ),
        mods: map::update(ms, mid, ModInstAddFunc(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    // Pass: Defined Tables
    inst_tables_done: {
        k: [InstTables(_, NormTableListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(idx >= 0 && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_tables_step: {
        k: [InstTables(mid, NormTableListCtor::Cons(NormTableCtor::Table(lo, hi, rt), rest), idx), ..],
        tables: ts,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstTables(mid, rest, idx + 1), ..],
        tables: map::update(ts, addr, TableInstCtor::TableInst(hi, lo, DefaultValForType(rt), map::empty())),
        mods: map::update(ms, mid, ModInstAddTable(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    // Pass: Defined Memories
    inst_mems_done: {
        k: [InstMems(_, NormMemListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(idx >= 0 && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_mems_step: {
        k: [InstMems(mid, NormMemListCtor::Cons(NormMemCtor::Mem(lo, hi), rest), idx), ..],
        mems: mems,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstMems(mid, rest, idx + 1), ..],
        mems: map::update(mems, addr, MemInstCtor::MemInst(hi, lo, bytes::pad_right(bytes::empty(), lo * PAGE_SIZE, 0))),
        mods: map::update(ms, mid, ModInstAddMem(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    // Pass: Defined Globals (evaluate init expression)
    inst_globals_done: {
        k: [InstGlobals(_, NormGlobalListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(idx >= 0 && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_globals_step: {
        k: [InstGlobals(mid, NormGlobalListCtor::Cons(NormGlobalCtor::Global(mut_, ty, init), rest), idx), ..],
        valstack: saved_stack,
        globals: gs,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            ExecInstrs(init),
            FinishGlobalInit(addr, saved_stack),
            InstGlobals(mid, rest, idx + 1),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        globals: map::update(gs, addr, GlobalInstCtor::GlobalInst(mut_, DefaultValForType(ty))),
        mods: map::update(ms, mid, ModInstAddGlobal(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    #[k::requires(map::in_keys(addr, gs) && k::is!(GlobalInst, map::get(gs, addr)))]
    finish_global_init: {
        k: [FinishGlobalInit(addr, saved_stack), ..],
        valstack: [v, _rest @ ..],
        globals: gs,
        status: Running(),
    } => {
        k: [..],
        valstack: saved_stack,
        globals: map::update(gs, addr, SetGlobalVal(map::get(gs, addr), v)),
        status: Running(),
    };

    // Pass: Exports
    inst_exports_done: {
        k: [InstExports(_, NormExportListCtor::Nil()), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_exports_step: {
        k: [InstExports(mid, NormExportListCtor::Cons(NormExportCtor::Export(name, kind, idx), rest)), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [InstExports(mid, rest), ..],
        mods: map::update(
            ms,
            mid,
            ModInstAddExport(map::get(ms, mid), name, MakeExternValFromMod(map::get(ms, mid), kind, idx)),
        ),
        status: Running(),
    };

    // Pass: Element segments
    inst_elems_done: {
        k: [InstElems(_, NormElemListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_elems_decl: {
        k: [InstElems(mid, NormElemListCtor::Cons(NormElemCtor::Declarative(), rest), idx), ..],
        elems: es,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstElems(mid, rest, idx + 1), ..],
        elems: map::update(es, addr, ElemInstCtor::ElemInst(ValListCtor::Nil(), true)),
        mods: map::update(ms, mid, ModInstAddElem(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_elems_passive: {
        k: [InstElems(mid, NormElemListCtor::Cons(NormElemCtor::Passive(items), rest), idx), ..],
        elems: es,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            EvalElemItems(items, ValListCtor::Nil(), ElemDestCtor::Passive(addr)),
            InstElems(mid, rest, idx + 1),
            ..
        ],
        elems: map::update(es, addr, ElemInstCtor::ElemInst(ValListCtor::Nil(), false)),
        mods: map::update(ms, mid, ModInstAddElem(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_elems_active: {
        k: [InstElems(mid, NormElemListCtor::Cons(NormElemCtor::Active(tbl_idx, offset, items), rest), idx), ..],
        elems: es,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            EvalElemItems(items, ValListCtor::Nil(), ElemDestCtor::Active(addr, tbl_idx, offset)),
            InstElems(mid, rest, idx + 1),
            ..
        ],
        elems: map::update(es, addr, ElemInstCtor::ElemInst(ValListCtor::Nil(), true)),
        mods: map::update(ms, mid, ModInstAddElem(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    // Evaluate element item expressions one by one
    eval_elem_items_step: {
        k: [EvalElemItems(NormInstrListCtor::Cons(expr, rest), acc, dest), ..],
        valstack: saved_stack,
        status: Running(),
    } => {
        k: [
            ExecInstrs(expr),
            FinishElemItem(rest, acc, dest, saved_stack),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    finish_elem_item: {
        k: [FinishElemItem(rest, acc, dest, saved_stack), ..],
        valstack: [v, _rest @ ..],
        status: Running(),
    } => {
        k: [EvalElemItems(rest, AppendValList(acc, ValListCtor::Cons(v, ValListCtor::Nil())), dest), ..],
        valstack: saved_stack,
        status: Running(),
    };

    eval_elem_items_passive_done: {
        k: [EvalElemItems(NormInstrListCtor::Nil(), vals, ElemDestCtor::Passive(addr)), ..],
        elems: es,
        status: Running(),
    } => {
        k: [..],
        elems: map::update(es, addr, ElemInstCtor::ElemInst(vals, false)),
        status: Running(),
    };

    eval_elem_items_active_done: {
        k: [EvalElemItems(NormInstrListCtor::Nil(), vals, ElemDestCtor::Active(_, tbl_idx, offset)), ..],
        valstack: saved_stack,
        status: Running(),
    } => {
        k: [
            ExecInstrs(offset),
            FinishElemActive(tbl_idx, vals, saved_stack),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl_idx), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl_idx)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl_idx)), off, ValListLen(vals))
    )]
    finish_elem_active_ok: {
        k: [FinishElemActive(tbl_idx, vals, saved_stack), ..],
        valstack: [ValCtor::ValI32(off), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: saved_stack,
        curmod: mid,
        tables: map::update(
            ts,
            ModTableAddr(map::get(ms, mid), tbl_idx),
            TableWriteValList(map::get(ts, ModTableAddr(map::get(ms, mid), tbl_idx)), off, 0, ValListLen(vals), vals),
        ),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    finish_elem_active_oob: {
        k: [FinishElemActive(tbl_idx, vals, _), ..],
        valstack: [ValCtor::ValI32(off), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds table access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    // Pass: Data segments
    inst_datas_done: {
        k: [InstDatas(_, NormDataListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_datas_passive: {
        k: [InstDatas(mid, NormDataListCtor::Cons(NormDataCtor::Passive(db), rest), idx), ..],
        datas: ds,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [InstDatas(mid, rest, idx + 1), ..],
        datas: map::update(ds, addr, DataInstCtor::DataInst(db, false)),
        mods: map::update(ms, mid, ModInstAddData(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_datas_active: {
        k: [InstDatas(mid, NormDataListCtor::Cons(NormDataCtor::Active(mem_idx, offset, db), rest), idx), ..],
        valstack: saved_stack,
        datas: ds,
        mods: ms,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            ExecInstrs(offset),
            FinishDataActive(mem_idx, db, saved_stack),
            InstDatas(mid, rest, idx + 1),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        datas: map::update(ds, addr, DataInstCtor::DataInst(bytes::empty(), true)),
        mods: map::update(ms, mid, ModInstAddData(map::get(ms, mid), idx, addr)),
        nextaddr: addr + 1,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), mem_idx), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), mem_idx)))
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), mem_idx)), off, bytes::length(db))
    )]
    finish_data_active_ok: {
        k: [FinishDataActive(mem_idx, db, saved_stack), ..],
        valstack: [ValCtor::ValI32(off), _rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: saved_stack,
        curmod: mid,
        mems: map::update(
            mems,
            ModMemAddr(map::get(ms, mid), mem_idx),
            MemWriteSlice(map::get(mems, ModMemAddr(map::get(ms, mid), mem_idx)), off, db),
        ),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    finish_data_active_oob: {
        k: [FinishDataActive(mem_idx, db, _), ..],
        valstack: [ValCtor::ValI32(off), _rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds memory access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    // Pass: Finish instantiation (save active/named instance + run start func if present)
    #[k::requires(start < 0)]
    inst_finish_no_start: {
        k: [InstFinish(mid, name, start, save_active, saved_mod), ..],
        curmod: _,
        activeinst: prev_active,
        script_ids: named,
        status: Running(),
    } => {
        k: [..],
        curmod: saved_mod,
        activeinst: MaybeSetActiveCore(save_active, mid, prev_active),
        script_ids: MaybeBindNamedCore(save_active, name, mid, named),
        status: Running(),
    };

    #[k::requires(start >= 0 && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    inst_finish_with_start: {
        k: [InstFinish(mid, name, start, save_active, saved_mod), ..],
        curmod: _,
        mods: ms,
        activeinst: prev_active,
        script_ids: named,
        status: Running(),
    } => {
        k: [CallCoreAddr(ModFuncAddr(map::get(ms, mid), start)), ..],
        curmod: saved_mod,
        mods: ms,
        activeinst: MaybeSetActiveCore(save_active, mid, prev_active),
        script_ids: MaybeBindNamedCore(save_active, name, mid, named),
        status: Running(),
    };
}

#[k::function(total, internal)]
pub fn MaybeSetActiveCore(
    save_active: Term<Bool>,
    mid: Term<Int>,
    prev: Term<RegInst>,
) -> Term<RegInst> {
    if save_active {
        RegInstCtor::RegCore(mid)
    } else {
        prev
    }
}

#[k::function(total, internal)]
pub fn MaybeBindNamedCore(
    save_active: Term<Bool>,
    name: Term<string::String>,
    mid: Term<Int>,
    named: Term<Map<string::String, RegInst>>,
) -> Term<Map<string::String, RegInst>> {
    if save_active && name != "" {
        map::update(named, name, RegInstCtor::RegCore(mid))
    } else {
        named
    }
}

// ---------------------------------------------------------------------------
// Store mutation helpers (MemInst, TableInst, GlobalInst)
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn SetGlobalVal(g: Term<GlobalInst>, v: Term<Val>) -> Term<GlobalInst>;

k::equations! {
    for SetGlobalVal;
    sgv: (GlobalInstCtor::GlobalInst(m, _), v) => GlobalInstCtor::GlobalInst(m, v);
}

#[k::function(total, internal)]
pub fn GetGlobalVal(g: Term<GlobalInst>) -> Term<Val>;

k::equations! {
    for GetGlobalVal;
    ggv: GlobalInstCtor::GlobalInst(_, v) => v;
}

#[k::function(total, internal)]
pub fn MemFitsRange(m: Term<MemInst>, off: Term<Int>, len: Term<Int>) -> Term<Bool>;

k::equations! {
    for MemFitsRange;
    mfr: (MemInstCtor::MemInst(_, _, data), off, len) => off >= 0 && len >= 0 && off + len <= bytes::length(data);
}

#[k::function(
    total,
    assumed = "MemFitsRange checked before calling MemReadSlice",
    internal
)]
pub fn MemReadSlice(m: Term<MemInst>, off: Term<Int>, len: Term<Int>) -> Term<Bytes>;

k::equations! {
    for MemReadSlice;
    mrs: (MemInstCtor::MemInst(_, _, data), off, len) => bytes::substr(data, off, off + len);
}

#[k::function(
    total,
    assumed = "MemFitsRange checked before calling MemWriteSlice",
    internal
)]
pub fn MemWriteSlice(m: Term<MemInst>, off: Term<Int>, slice: Term<Bytes>) -> Term<MemInst>;

k::equations! {
    for MemWriteSlice;

    #[k::requires(bytes::length(slice) == 0)]
    mws_empty: (MemInstCtor::MemInst(max, pages, data), _, slice) =>
        MemInstCtor::MemInst(max, pages, data);

    #[k::requires(bytes::length(slice) > 0)]
    mws: (MemInstCtor::MemInst(max, pages, data), off, slice) =>
        MemInstCtor::MemInst(max, pages, bytes::replace_at(data, off, slice));
}

#[k::function(total, internal)]
pub fn MemPages(m: Term<MemInst>) -> Term<Int>;

k::equations! {
    for MemPages;
    mp: MemInstCtor::MemInst(_, pages, _) => pages;
}

#[k::function(total, internal)]
pub fn MemCanGrow(m: Term<MemInst>, delta: Term<Int>) -> Term<Bool>;

k::equations! {
    for MemCanGrow;
    mcg: (MemInstCtor::MemInst(max, pages, _), delta) =>
        delta >= 0 && pages + delta <= 65536 && (max < 0 || pages + delta <= max);
}

#[k::function(
    total,
    assumed = "MemCanGrow checked before calling MemGrowBy",
    internal
)]
pub fn MemGrowBy(m: Term<MemInst>, delta: Term<Int>) -> Term<MemInst>;

k::equations! {
    for MemGrowBy;
    mgb: (MemInstCtor::MemInst(max, pages, data), delta) =>
        MemInstCtor::MemInst(max, pages + delta, bytes::pad_right(data, (pages + delta) * PAGE_SIZE, 0));
}

#[k::function(total, internal)]
pub fn TableFitsRange(t: Term<TableInst>, off: Term<Int>, len: Term<Int>) -> Term<Bool>;

k::equations! {
    for TableFitsRange;
    tfr: (TableInstCtor::TableInst(_, size, _, _), off, len) => off >= 0 && len >= 0 && off + len <= size;
}

#[k::function(total, internal)]
pub fn TableSizeVal(t: Term<TableInst>) -> Term<Int>;

k::equations! {
    for TableSizeVal;
    tsv: TableInstCtor::TableInst(_, size, _, _) => size;
}

#[k::function(total, internal)]
pub fn TableGetVal(t: Term<TableInst>, idx: Term<Int>) -> Term<Val>;

k::equations! {
    for TableGetVal;
    tgv: (TableInstCtor::TableInst(_, _, null_val, elems), idx) => TableElemAt(elems, idx, null_val);
}

#[k::function(total, internal)]
pub fn TableSetVal(t: Term<TableInst>, idx: Term<Int>, v: Term<Val>) -> Term<TableInst>;

k::equations! {
    for TableSetVal;
    tsvv: (TableInstCtor::TableInst(max, size, null_val, elems), idx, v) =>
        TableInstCtor::TableInst(max, size, null_val, map::update(elems, idx, v));
}

#[k::function(total, internal)]
pub fn TableCanGrow(t: Term<TableInst>, delta: Term<Int>) -> Term<Bool>;

k::equations! {
    for TableCanGrow;
    tcg: (TableInstCtor::TableInst(max, size, _, _), delta) =>
        delta >= 0 && size + delta < 4294967296 && (max < 0 || size + delta <= max);
}

#[k::function(total, internal)]
pub fn TableGrowBy(t: Term<TableInst>, delta: Term<Int>, init: Term<Val>) -> Term<TableInst>;

k::equations! {
    for TableGrowBy;
    tgb: (TableInstCtor::TableInst(max, size, null_val, elems), delta, init) =>
        TableInstCtor::TableInst(max, size + delta, null_val, FillTableElems(elems, size, delta, init));
}

#[k::function(total, internal)]
pub fn TableFillRange(
    t: Term<TableInst>,
    d: Term<Int>,
    n: Term<Int>,
    v: Term<Val>,
) -> Term<TableInst>;

k::equations! {
    for TableFillRange;
    tflr: (TableInstCtor::TableInst(max, size, null_val, elems), d, n, v) =>
        TableInstCtor::TableInst(max, size, null_val, FillTableElems(elems, d, n, v));
}

#[k::function(total, internal)]
pub fn TableWriteValList(
    t: Term<TableInst>,
    d: Term<Int>,
    s: Term<Int>,
    n: Term<Int>,
    vals: Term<ValList>,
) -> Term<TableInst>;

k::equations! {
    for TableWriteValList;
    twvl: (TableInstCtor::TableInst(max, size, null_val, elems), d, s, n, vals) =>
        TableInstCtor::TableInst(max, size, null_val, InitTableFromValList(elems, d, s, n, vals));
}

#[k::function(total, internal)]
pub fn TableCopyFrom(
    dst: Term<TableInst>,
    src: Term<TableInst>,
    d: Term<Int>,
    s: Term<Int>,
    n: Term<Int>,
) -> Term<TableInst>;

k::equations! {
    for TableCopyFrom;
    tcf: (TableInstCtor::TableInst(dmax, dsize, dnull, delems), TableInstCtor::TableInst(_, _, snull, selems), d, s, n) =>
        TableInstCtor::TableInst(dmax, dsize, dnull, CopyTableElems(delems, selems, snull, d, s, n));
}

#[k::function(total, internal)]
pub fn DataBytes(d: Term<DataInst>) -> Term<Bytes>;

k::equations! {
    for DataBytes;
    db_get: DataInstCtor::DataInst(data, _) => data;
}

#[k::function(total, internal)]
pub fn ElemVals(e: Term<ElemInst>) -> Term<ValList>;

k::equations! {
    for ElemVals;
    ev_get: ElemInstCtor::ElemInst(vals, _) => vals;
}

#[k::function(total, internal)]
pub fn FuncInstType(f: Term<FuncInst>) -> Term<NormFuncType>;

k::equations! {
    for FuncInstType;
    fit_w:  FuncInstCtor::WasmFunc(_, ft, _, _) => ft;
    fit_u:  FuncInstCtor::UnresolvedFunc(_, _, ft) => ft;
    fit_cl: FuncInstCtor::CanonLowerFunc(_, _, _, ft) => ft;
    fit_rn: FuncInstCtor::CanonResourceNew(_, _) =>
        NormFuncTypeCtor::FuncType(
            NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil()),
            NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil()),
        );
    fit_rd: FuncInstCtor::CanonResourceDrop(_, _) =>
        NormFuncTypeCtor::FuncType(
            NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil()),
            NormValTypeListCtor::Nil(),
        );
    fit_rr: FuncInstCtor::CanonResourceRep(_, _) =>
        NormFuncTypeCtor::FuncType(
            NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil()),
            NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil()),
        );
}

#[k::function(total, internal)]
pub fn FuncParamCount(f: Term<FuncInst>) -> Term<Int>;

k::equations! {
    for FuncParamCount;
    fpc_w: FuncInstCtor::WasmFunc(_, ft, _, _) => FuncTypeParamCount(ft);
    fpc_u: FuncInstCtor::UnresolvedFunc(_, _, ft) => FuncTypeParamCount(ft);
    fpc_cl: FuncInstCtor::CanonLowerFunc(_, _, _, ft) => FuncTypeParamCount(ft);
    fpc_rn: FuncInstCtor::CanonResourceNew(_, _) => 1;
    fpc_rd: FuncInstCtor::CanonResourceDrop(_, _) => 1;
    fpc_rr: FuncInstCtor::CanonResourceRep(_, _) => 1;
}

// ---------------------------------------------------------------------------
// Core Wasm Invocation & Instruction Execution Rules
// ---------------------------------------------------------------------------

k::rules! {
    for WasmMachine;
    use CoreCallControl::*;
    use CoreInstControl::*;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;
    use NormInstrCtor::*;
    use ValCtor::*;

    // Top-level `(invoke ...)` on a Core Wasm module instance
    #[k::requires(
        ExternValAddr(LookupModExport(mid, name, ms)) >= 0
        && map::in_keys(ExternValAddr(LookupModExport(mid, name, ms)), fs)
        && k::is!(FuncInst, map::get(fs, ExternValAddr(LookupModExport(mid, name, ms))))
    )]
    invoke_core_export: {
        k: [InvokeInst(RegInstCtor::RegCore(mid), name, args), ..],
        valstack: saved_stack,
        funcs: fs,
        mods: ms,
        status: Running(),
    } => {
        k: [
            CallCoreAddr(ExternValAddr(LookupModExport(mid, name, ms))),
            CollectCoreResults(FuncTypeResultCount(FuncInstType(map::get(fs, ExternValAddr(LookupModExport(mid, name, ms))))), saved_stack),
            ..
        ],
        valstack: PushValList(ResultsToValList(args), ValStackCtor::Empty()),
        funcs: fs,
        mods: ms,
        status: Running(),
    };

    #[k::requires(ExternValAddr(LookupModExport(mid, name, ms)) < 0)]
    #[k::rule(owise)]
    invoke_core_export_missing: {
        k: [InvokeInst(RegInstCtor::RegCore(mid), name, _), ..],
        mods: ms,
        status: Running(),
    } => {
        // A failed script lookup never invokes guest code. It cannot satisfy assert_trap.
        k: [..],
        mods: ms,
        status: Trapped("unknown export"),
    };

    collect_core_results: {
        k: [CollectCoreResults(arity, saved_stack), ..],
        valstack: s,
        results: prev,
        status: Running(),
    } => {
        k: [..],
        valstack: saved_stack,
        results: AppendResultList(prev, ValListToResults(TakeStackVals(arity, s, ValListCtor::Nil()))),
        status: Running(),
    };

    // Sequence `NormInstrs`
    exec_instrs_nil: {
        k: [ExecInstrs(NormInstrsCtor::Nil()), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    exec_instrs_cons: {
        k: [ExecInstrs(NormInstrsCtor::Cons(head, tail)), ..],
        status: Running(),
    } => {
        k: [ExecInstr(head), ExecInstrs(tail), ..],
        status: Running(),
    };

    // -- Control --
    exec_unreachable: {
        k: [ExecInstr(NUnreachable()), ..],
        status: Running(),
    } => {
        k: [Trap("unreachable"), ..],
        status: Running(),
    };

    exec_nop: {
        k: [ExecInstr(NNop()), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    exec_float_unsupported: {
        k: [ExecInstr(NFloatUnsupported()), ..],
        status: Running(),
    } => {
        k: [Trap("floats not supported"), ..],
        status: Running(),
    };

    exec_block: {
        k: [ExecInstr(NBlock(p, r, body)), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [
            ExecInstrs(body),
            Label(r, r, NormInstrsCtor::Nil(), DropStackVals(p, s)),
            ..
        ],
        valstack: PushValList(TakeStackVals(p, s, ValListCtor::Nil()), ValStackCtor::Empty()),
        status: Running(),
    };

    exec_loop: {
        k: [ExecInstr(NLoop(p, r, body)), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [
            ExecInstrs(body),
            Label(p, r, NormInstrsCtor::Cons(NLoop(p, r, body), NormInstrsCtor::Nil()), DropStackVals(p, s)),
            ..
        ],
        valstack: PushValList(TakeStackVals(p, s, ValListCtor::Nil()), ValStackCtor::Empty()),
        status: Running(),
    };

    #[k::requires(cond != 0)]
    exec_if_true: {
        k: [ExecInstr(NIf(p, r, then_body, _)), ..],
        valstack: [ValI32(cond), rest @ ..],
        status: Running(),
    } => {
        k: [ExecInstr(NBlock(p, r, then_body)), ..],
        valstack: rest,
        status: Running(),
    };

    exec_if_false: {
        k: [ExecInstr(NIf(p, r, _, else_body)), ..],
        valstack: [ValI32(0), rest @ ..],
        status: Running(),
    } => {
        k: [ExecInstr(NBlock(p, r, else_body)), ..],
        valstack: rest,
        status: Running(),
    };

    // Normal fallthrough past a `Label`: keep `end_arity` results and restore outer stack.
    label_normal_exit: {
        k: [Label(_, end_arity, _, saved_stack), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [..],
        valstack: PushValList(TakeStackVals(end_arity, s, ValListCtor::Nil()), saved_stack),
        status: Running(),
    };

    // Branching (`br`, `br_if`, `br_table`)
    exec_br: {
        k: [ExecInstr(NBr(depth)), ..],
        status: Running(),
    } => {
        k: [Br(depth), ..],
        status: Running(),
    };

    #[k::requires(cond != 0)]
    exec_br_if_taken: {
        k: [ExecInstr(NBrIf(depth)), ..],
        valstack: [ValI32(cond), rest @ ..],
        status: Running(),
    } => {
        k: [Br(depth), ..],
        valstack: rest,
        status: Running(),
    };

    exec_br_if_not_taken: {
        k: [ExecInstr(NBrIf(_)), ..],
        valstack: [ValI32(0), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        status: Running(),
    };

    exec_br_table: {
        k: [ExecInstr(NBrTable(targets, def)), ..],
        valstack: [ValI32(idx), rest @ ..],
        status: Running(),
    } => {
        k: [Br(LookupBrTable(targets, def, idx)), ..],
        valstack: rest,
        status: Running(),
    };

    // Unwind `Br(depth)` past remaining instructions
    br_unwind_instrs: {
        k: [Br(d), ExecInstrs(_), ..],
        status: Running(),
    } => {
        k: [Br(d), ..],
        status: Running(),
    };

    // `Br(0)` hits its target `Label`!
    br_hit_label: {
        k: [Br(0), Label(br_arity, _, cont, saved_stack), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [ExecInstrs(cont), ..],
        valstack: PushValList(TakeStackVals(br_arity, s, ValListCtor::Nil()), saved_stack),
        status: Running(),
    };

    // `Br(d)` with `d > 0` skips this `Label` and decrements `d`.
    #[k::requires(d > 0)]
    br_skip_label: {
        k: [Br(d), Label(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Br(d - 1), ..],
        status: Running(),
    };

    // `Br(0)` reaching a `Frame` (branching out of the function's implicit outer block!)
    br_hit_frame: {
        k: [Br(0), Frame(arity, saved_locals, saved_mod, saved_stack), ..],
        valstack: s,
        locals: _,
        curmod: _,
        status: Running(),
    } => {
        k: [..],
        valstack: PushValList(TakeStackVals(arity, s, ValListCtor::Nil()), saved_stack),
        locals: saved_locals,
        curmod: saved_mod,
        status: Running(),
    };

    // `return` unwinds straight to the enclosing `Frame`
    exec_return: {
        k: [ExecInstr(NReturn()), ..],
        status: Running(),
    } => {
        k: [Return(), ..],
        status: Running(),
    };

    ret_unwind_instrs: {
        k: [Return(), ExecInstrs(_), ..],
        status: Running(),
    } => {
        k: [Return(), ..],
        status: Running(),
    };

    ret_unwind_label: {
        k: [Return(), Label(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Return(), ..],
        status: Running(),
    };

    ret_hit_frame: {
        k: [Return(), Frame(arity, saved_locals, saved_mod, saved_stack), ..],
        valstack: s,
        locals: _,
        curmod: _,
        status: Running(),
    } => {
        k: [..],
        valstack: PushValList(TakeStackVals(arity, s, ValListCtor::Nil()), saved_stack),
        locals: saved_locals,
        curmod: saved_mod,
        status: Running(),
    };

    // Normal function fallthrough past `Frame`
    frame_normal_exit: {
        k: [Frame(arity, saved_locals, saved_mod, saved_stack), ..],
        valstack: s,
        locals: _,
        curmod: _,
        status: Running(),
    } => {
        k: [..],
        valstack: PushValList(TakeStackVals(arity, s, ValListCtor::Nil()), saved_stack),
        locals: saved_locals,
        curmod: saved_mod,
        status: Running(),
    };

    // Direct call: `call f`
    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    exec_call: {
        k: [ExecInstr(NCall(fidx)), ..],
        curmod: mid,
        mods: ms,
        status: Running(),
    } => {
        k: [CallCoreAddr(ModFuncAddr(map::get(ms, mid), fidx)), ..],
        curmod: mid,
        mods: ms,
        status: Running(),
    };

    // Indirect call: `call_indirect tbl ty`
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), elem_idx, 1)
    )]
    exec_call_indirect_lookup: {
        k: [ExecInstr(NCallIndirect(tbl, expected_ty)), ..],
        valstack: [ValI32(elem_idx), rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [CheckIndirectCall(TableGetVal(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), elem_idx), expected_ty, false), ..],
        valstack: rest,
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_call_indirect_oob: {
        k: [ExecInstr(NCallIndirect(_tbl, _)), ..],
        valstack: [ValI32(_elem_idx), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("undefined element"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    // Tail calls: `return_call f` & `return_call_indirect tbl ty`
    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModFuncAddr(map::get(ms, mid), fidx), fs)
        && k::is!(FuncInst, map::get(fs, ModFuncAddr(map::get(ms, mid), fidx)))
    )]
    exec_return_call: {
        k: [ExecInstr(NReturnCall(fidx)), ..],
        valstack: s,
        curmod: mid,
        funcs: fs,
        mods: ms,
        status: Running(),
    } => {
        k: [
            TailCall(
                ModFuncAddr(map::get(ms, mid), fidx),
                TakeStackVals(FuncParamCount(map::get(fs, ModFuncAddr(map::get(ms, mid), fidx))), s, ValListCtor::Nil()),
            ),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        funcs: fs,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), elem_idx, 1)
    )]
    exec_return_call_indirect_lookup: {
        k: [ExecInstr(NReturnCallIndirect(tbl, expected_ty)), ..],
        valstack: [ValI32(elem_idx), rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [CheckIndirectCall(TableGetVal(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), elem_idx), expected_ty, true), ..],
        valstack: rest,
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_return_call_indirect_oob: {
        k: [ExecInstr(NReturnCallIndirect(_tbl, _)), ..],
        valstack: [ValI32(_elem_idx), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("undefined element"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    // TailCall unwinding: discard everything up to the enclosing `Frame`, keep the `Frame`, then call!
    tc_unwind_instrs: {
        k: [TailCall(a, args), ExecInstrs(_), ..],
        status: Running(),
    } => {
        k: [TailCall(a, args), ..],
        status: Running(),
    };

    tc_unwind_label: {
        k: [TailCall(a, args), Label(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [TailCall(a, args), ..],
        status: Running(),
    };

    #[k::requires(map::in_keys(faddr, fs) && k::is!(FuncInst, map::get(fs, faddr)))]
    tc_hit_frame_wasm: {
        k: [TailCall(faddr, args), Frame(arity, saved_locals, saved_mod, saved_stack), ..],
        valstack: _,
        locals: _,
        curmod: _,
        funcs: fs,
        status: Running(),
    } => {
        k: [
            EnterTailWasmFunc(map::get(fs, faddr), args),
            Frame(arity, saved_locals, saved_mod, saved_stack),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        locals: map::empty(),
        curmod: saved_mod,
        funcs: fs,
        status: Running(),
    };

    // Core function entry (`CallCoreAddr`)
    #[k::requires(map::in_keys(faddr, fs) && k::is!(FuncInst, map::get(fs, faddr)))]
    call_core_addr_dispatch: {
        k: [CallCoreAddr(faddr), ..],
        funcs: fs,
        status: Running(),
    } => {
        k: [EnterCoreFunc(map::get(fs, faddr)), ..],
        funcs: fs,
        status: Running(),
    };

    enter_wasm_func: {
        k: [EnterCoreFunc(FuncInstCtor::WasmFunc(fmod, ft, ldefs, body)), ..],
        valstack: s,
        locals: saved_locals,
        curmod: saved_mod,
        status: Running(),
    } => {
        k: [
            ExecInstrs(body),
            Frame(FuncTypeResultCount(ft), saved_locals, saved_mod, DropStackVals(FuncTypeParamCount(ft), s)),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        locals: BindLocals(0, AppendValList(TakeStackVals(FuncTypeParamCount(ft), s, ValListCtor::Nil()), ldefs), map::empty()),
        curmod: fmod,
        status: Running(),
    };

    enter_tail_wasm_func: {
        k: [EnterTailWasmFunc(FuncInstCtor::WasmFunc(fmod, _, ldefs, body), args), ..],
        locals: _,
        curmod: _,
        status: Running(),
    } => {
        k: [ExecInstrs(body), ..],
        locals: BindLocals(0, AppendValList(args, ldefs), map::empty()),
        curmod: fmod,
        status: Running(),
    };

    enter_unresolved_func: {
        k: [EnterCoreFunc(FuncInstCtor::UnresolvedFunc(_, _, _)), ..],
        status: Running(),
    } => {
        k: [Trap("unresolved import"), ..],
        status: Running(),
    };

    enter_tail_unresolved_func: {
        k: [EnterTailWasmFunc(FuncInstCtor::UnresolvedFunc(_, _, _), _), ..],
        status: Running(),
    } => {
        k: [Trap("unresolved import"), ..],
        status: Running(),
    };

    // -- Parametric --
    exec_drop: {
        k: [ExecInstr(NDrop()), ..],
        valstack: [_, rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        status: Running(),
    };

    #[k::requires(cond != 0)]
    exec_select_true: {
        k: [ExecInstr(NSelect()), ..],
        valstack: [ValI32(cond), _, v1, rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [v1, ..rest],
        status: Running(),
    };

    exec_select_false: {
        k: [ExecInstr(NSelect()), ..],
        valstack: [ValI32(0), v2, _, rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [v2, ..rest],
        status: Running(),
    };

    // -- Variables --
    #[k::requires(map::in_keys(idx, ls) && k::is!(Val, map::get(ls, idx)))]
    exec_local_get: {
        k: [ExecInstr(NLocalGet(idx)), ..],
        valstack: s,
        locals: ls,
        status: Running(),
    } => {
        k: [..],
        valstack: [map::get(ls, idx), ..s],
        locals: ls,
        status: Running(),
    };

    exec_local_set: {
        k: [ExecInstr(NLocalSet(idx)), ..],
        valstack: [v, rest @ ..],
        locals: ls,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        locals: map::update(ls, idx, v),
        status: Running(),
    };

    exec_local_tee: {
        k: [ExecInstr(NLocalTee(idx)), ..],
        valstack: [v, rest @ ..],
        locals: ls,
        status: Running(),
    } => {
        k: [..],
        valstack: [v, ..rest],
        locals: map::update(ls, idx, v),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModGlobalAddr(map::get(ms, mid), idx), gs)
        && k::is!(GlobalInst, map::get(gs, ModGlobalAddr(map::get(ms, mid), idx)))
    )]
    exec_global_get: {
        k: [ExecInstr(NGlobalGet(idx)), ..],
        valstack: s,
        curmod: mid,
        globals: gs,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [GetGlobalVal(map::get(gs, ModGlobalAddr(map::get(ms, mid), idx))), ..s],
        curmod: mid,
        globals: gs,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModGlobalAddr(map::get(ms, mid), idx), gs)
        && k::is!(GlobalInst, map::get(gs, ModGlobalAddr(map::get(ms, mid), idx)))
    )]
    exec_global_set: {
        k: [ExecInstr(NGlobalSet(idx)), ..],
        valstack: [v, rest @ ..],
        curmod: mid,
        globals: gs,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        globals: map::update(gs, ModGlobalAddr(map::get(ms, mid), idx), SetGlobalVal(map::get(gs, ModGlobalAddr(map::get(ms, mid), idx)), v)),
        mods: ms,
        status: Running(),
    };

    // -- Reference types & Table instructions --
    exec_ref_null_func: {
        k: [ExecInstr(NRefNullFunc()), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValFuncRef(-1), ..s],
        status: Running(),
    };

    exec_ref_null_extern: {
        k: [ExecInstr(NRefNullExtern()), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValExternRef(-1), ..s],
        status: Running(),
    };

    exec_ref_is_null_func: {
        k: [ExecInstr(NRefIsNull()), ..],
        valstack: [ValFuncRef(a), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(BoolToI32(a < 0)), ..rest],
        status: Running(),
    };

    exec_ref_is_null_ext: {
        k: [ExecInstr(NRefIsNull()), ..],
        valstack: [ValExternRef(a), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(BoolToI32(a < 0)), ..rest],
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    exec_ref_func: {
        k: [ExecInstr(NRefFunc(fidx)), ..],
        valstack: s,
        curmod: mid,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValFuncRef(ModFuncAddr(map::get(ms, mid), fidx)), ..s],
        curmod: mid,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), idx, 1)
    )]
    exec_table_get_ok: {
        k: [ExecInstr(NTableGet(tbl)), ..],
        valstack: [ValI32(idx), rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [TableGetVal(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), idx), ..rest],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_table_get_oob: {
        k: [ExecInstr(NTableGet(_tbl)), ..],
        valstack: [ValI32(_idx), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds table access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), idx, 1)
    )]
    exec_table_set_ok: {
        k: [ExecInstr(NTableSet(tbl)), ..],
        valstack: [v, ValI32(idx), rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        tables: map::update(ts, ModTableAddr(map::get(ms, mid), tbl), TableSetVal(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), idx, v)),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_table_set_oob: {
        k: [ExecInstr(NTableSet(_tbl)), ..],
        valstack: [_, ValI32(_idx), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds table access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
    )]
    exec_table_size: {
        k: [ExecInstr(NTableSize(tbl)), ..],
        valstack: s,
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(TableSizeVal(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))), ..s],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && TableCanGrow(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), delta)
    )]
    exec_table_grow_ok: {
        k: [ExecInstr(NTableGrow(tbl)), ..],
        valstack: [ValI32(delta), init, rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(TableSizeVal(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))), ..rest],
        curmod: mid,
        tables: map::update(ts, ModTableAddr(map::get(ms, mid), tbl), TableGrowBy(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), delta, init)),
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && !TableCanGrow(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), delta)
    )]
    #[k::rule(owise)]
    exec_table_grow_fail: {
        k: [ExecInstr(NTableGrow(tbl)), ..],
        valstack: [ValI32(delta), _, rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(Chop32(-1)), ..rest],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), d, n)
    )]
    exec_table_fill_ok: {
        k: [ExecInstr(NTableFill(tbl)), ..],
        valstack: [ValI32(n), v, ValI32(d), rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        tables: map::update(ts, ModTableAddr(map::get(ms, mid), tbl), TableFillRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), d, n, v)),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_table_fill_oob: {
        k: [ExecInstr(NTableFill(_tbl)), ..],
        valstack: [ValI32(_n), _, ValI32(_d), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds table access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), tbl), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), tbl)))
        && map::in_keys(ModElemAddr(map::get(ms, mid), el), es)
        && k::is!(ElemInst, map::get(es, ModElemAddr(map::get(ms, mid), el)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), d, n)
        && s >= 0 && n >= 0 && s + n <= ValListLen(ElemVals(map::get(es, ModElemAddr(map::get(ms, mid), el))))
    )]
    exec_table_init_ok: {
        k: [ExecInstr(NTableInit(tbl, el)), ..],
        valstack: [ValI32(n), ValI32(s), ValI32(d), rest @ ..],
        curmod: mid,
        tables: ts,
        elems: es,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        tables: map::update(
            ts,
            ModTableAddr(map::get(ms, mid), tbl),
            TableWriteValList(map::get(ts, ModTableAddr(map::get(ms, mid), tbl)), d, s, n, ElemVals(map::get(es, ModElemAddr(map::get(ms, mid), el)))),
        ),
        elems: es,
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_table_init_oob: {
        k: [ExecInstr(NTableInit(_tbl, _el)), ..],
        valstack: [ValI32(_n), ValI32(_s), ValI32(_d), _rest @ ..],
        curmod: mid,
        tables: ts,
        elems: es,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds table access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        elems: es,
        mods: ms,
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    exec_elem_drop: {
        k: [ExecInstr(NElemDrop(el)), ..],
        curmod: mid,
        elems: es,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        curmod: mid,
        elems: map::update(es, ModElemAddr(map::get(ms, mid), el), ElemInstCtor::ElemInst(ValListCtor::Nil(), true)),
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModTableAddr(map::get(ms, mid), dst), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), dst)))
        && map::in_keys(ModTableAddr(map::get(ms, mid), src), ts)
        && k::is!(TableInst, map::get(ts, ModTableAddr(map::get(ms, mid), src)))
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), dst)), d, n)
        && TableFitsRange(map::get(ts, ModTableAddr(map::get(ms, mid), src)), s, n)
    )]
    exec_table_copy_ok: {
        k: [ExecInstr(NTableCopy(dst, src)), ..],
        valstack: [ValI32(n), ValI32(s), ValI32(d), rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        tables: map::update(
            ts,
            ModTableAddr(map::get(ms, mid), dst),
            TableCopyFrom(
                map::get(ts, ModTableAddr(map::get(ms, mid), dst)),
                map::get(ts, ModTableAddr(map::get(ms, mid), src)),
                d, s, n,
            ),
        ),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_table_copy_oob: {
        k: [ExecInstr(NTableCopy(_dst, _src)), ..],
        valstack: [ValI32(_n), ValI32(_s), ValI32(_d), _rest @ ..],
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds table access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        tables: ts,
        mods: ms,
        status: Running(),
    };

    // -- Memory & Bulk Memory --
    #[k::rule(priority = 40)]
    exec_load_float: {
        k: [ExecInstr(NLoad(MemLoadKindCtor::FloatUnsupported(), _)), ..],
        status: Running(),
    } => {
        k: [Trap("floats not supported"), ..],
        status: Running(),
    };

    #[k::rule(priority = 40)]
    exec_store_float: {
        k: [ExecInstr(NStore(MemStoreKindCtor::FloatUnsupported(), _)), ..],
        status: Running(),
    } => {
        k: [Trap("floats not supported"), ..],
        status: Running(),
    };

    #[k::requires(
        LoadWidth(kind) > 0
        && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), base + off, LoadWidth(kind))
    )]
    exec_load_ok: {
        k: [ExecInstr(NLoad(kind, off)), ..],
        valstack: [ValI32(base), rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [DecodeLoadedBytes(kind, MemReadSlice(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), base + off, LoadWidth(kind))), ..rest],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(LoadWidth(kind) > 0)]
    #[k::rule(owise)]
    exec_load_oob: {
        k: [ExecInstr(NLoad(kind, _off)), ..],
        valstack: [ValI32(_base), _rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds memory access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        StoreWidth(kind) > 0
        && map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), base + off, StoreWidth(kind))
    )]
    exec_store_ok: {
        k: [ExecInstr(NStore(kind, off)), ..],
        valstack: [v, ValI32(base), rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        mems: map::update(
            mems,
            ModMemAddr(map::get(ms, mid), 0),
            MemWriteSlice(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), base + off, EncodeStoredBytes(kind, v)),
        ),
        mods: ms,
        status: Running(),
    };

    #[k::requires(StoreWidth(kind) > 0)]
    #[k::rule(owise)]
    exec_store_oob: {
        k: [ExecInstr(NStore(kind, _off)), ..],
        valstack: [_, ValI32(_base), _rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds memory access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
    )]
    exec_mem_size: {
        k: [ExecInstr(NMemSize()), ..],
        valstack: s,
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(MemPages(map::get(mems, ModMemAddr(map::get(ms, mid), 0)))), ..s],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && MemCanGrow(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), delta)
    )]
    exec_mem_grow_ok: {
        k: [ExecInstr(NMemGrow()), ..],
        valstack: [ValI32(delta), rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(MemPages(map::get(mems, ModMemAddr(map::get(ms, mid), 0)))), ..rest],
        curmod: mid,
        mems: map::update(mems, ModMemAddr(map::get(ms, mid), 0), MemGrowBy(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), delta)),
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && !MemCanGrow(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), delta)
    )]
    #[k::rule(owise)]
    exec_mem_grow_fail: {
        k: [ExecInstr(NMemGrow()), ..],
        valstack: [ValI32(delta), rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(Chop32(-1)), ..rest],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), d, n)
    )]
    exec_mem_fill_ok: {
        k: [ExecInstr(NMemFill()), ..],
        valstack: [ValI32(n), ValI32(v), ValI32(d), rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        mems: map::update(
            mems,
            ModMemAddr(map::get(ms, mid), 0),
            MemWriteSlice(
                map::get(mems, ModMemAddr(map::get(ms, mid), 0)),
                d,
                bytes::pad_right(bytes::empty(), n, int::rem_euclid(v, 256)),
            ),
        ),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_mem_fill_oob: {
        k: [ExecInstr(NMemFill()), ..],
        valstack: [ValI32(_n), _, ValI32(_d), _rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds memory access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), s, n)
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), d, n)
    )]
    exec_mem_copy_ok: {
        k: [ExecInstr(NMemCopy()), ..],
        valstack: [ValI32(n), ValI32(s), ValI32(d), rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        mems: map::update(
            mems,
            ModMemAddr(map::get(ms, mid), 0),
            MemWriteSlice(
                map::get(mems, ModMemAddr(map::get(ms, mid), 0)),
                d,
                MemReadSlice(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), s, n),
            ),
        ),
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_mem_copy_oob: {
        k: [ExecInstr(NMemCopy()), ..],
        valstack: [ValI32(_n), ValI32(_s), ValI32(_d), _rest @ ..],
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds memory access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        mems: mems,
        mods: ms,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid))
        && map::in_keys(ModMemAddr(map::get(ms, mid), 0), mems)
        && k::is!(MemInst, map::get(mems, ModMemAddr(map::get(ms, mid), 0)))
        && map::in_keys(ModDataAddr(map::get(ms, mid), didx), ds)
        && k::is!(DataInst, map::get(ds, ModDataAddr(map::get(ms, mid), didx)))
        && MemFitsRange(map::get(mems, ModMemAddr(map::get(ms, mid), 0)), d, n)
        && s >= 0 && n >= 0 && s + n <= bytes::length(DataBytes(map::get(ds, ModDataAddr(map::get(ms, mid), didx))))
    )]
    exec_mem_init_ok: {
        k: [ExecInstr(NMemInit(didx)), ..],
        valstack: [ValI32(n), ValI32(s), ValI32(d), rest @ ..],
        curmod: mid,
        mems: mems,
        datas: ds,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        curmod: mid,
        mems: map::update(
            mems,
            ModMemAddr(map::get(ms, mid), 0),
            MemWriteSlice(
                map::get(mems, ModMemAddr(map::get(ms, mid), 0)),
                d,
                bytes::substr(DataBytes(map::get(ds, ModDataAddr(map::get(ms, mid), didx))), s, s + n),
            ),
        ),
        datas: ds,
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_mem_init_oob: {
        k: [ExecInstr(NMemInit(_didx)), ..],
        valstack: [ValI32(_n), ValI32(_s), ValI32(_d), _rest @ ..],
        curmod: mid,
        mems: mems,
        datas: ds,
        mods: ms,
        status: Running(),
    } => {
        k: [Trap("out of bounds memory access"), ..],
        valstack: ValStackCtor::Empty(),
        curmod: mid,
        mems: mems,
        datas: ds,
        mods: ms,
        status: Running(),
    };

    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    exec_data_drop: {
        k: [ExecInstr(NDataDrop(didx)), ..],
        curmod: mid,
        datas: ds,
        mods: ms,
        status: Running(),
    } => {
        k: [..],
        curmod: mid,
        datas: map::update(ds, ModDataAddr(map::get(ms, mid), didx), DataInstCtor::DataInst(bytes::empty(), true)),
        mods: ms,
        status: Running(),
    };

    // -- Numeric constants & operations --
    exec_i32_const: {
        k: [ExecInstr(NI32Const(v)), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(Chop32(v)), ..s],
        status: Running(),
    };

    exec_i64_const: {
        k: [ExecInstr(NI64Const(v)), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI64(Chop64(v)), ..s],
        status: Running(),
    };

    exec_i32_unop: {
        k: [ExecInstr(NI32Un(op)), ..],
        valstack: [ValI32(v), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(EvalI32UnOp(op, v)), ..rest],
        status: Running(),
    };

    exec_i64_unop: {
        k: [ExecInstr(NI64Un(op)), ..],
        valstack: [ValI64(v), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [EvalI64UnOp(op, v), ..rest],
        status: Running(),
    };

    #[k::requires(!IsDivOrRemTrap32(op, a, b))]
    exec_i32_binop_ok: {
        k: [ExecInstr(NI32Bin(op)), ..],
        valstack: [ValI32(b), ValI32(a), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(EvalI32BinOp(op, a, b)), ..rest],
        status: Running(),
    };

    #[k::requires(IsDivOrRemTrap32(op, a, b))]
    exec_i32_binop_trap: {
        k: [ExecInstr(NI32Bin(op)), ..],
        valstack: [ValI32(b), ValI32(a), _rest @ ..],
        status: Running(),
    } => {
        k: [Trap("integer divide by zero or overflow"), ..],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    #[k::requires(!IsDivOrRemTrap64(op, a, b))]
    exec_i64_binop_ok: {
        k: [ExecInstr(NI64Bin(op)), ..],
        valstack: [ValI64(b), ValI64(a), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [EvalI64BinOp(op, a, b), ..rest],
        status: Running(),
    };

    #[k::requires(IsDivOrRemTrap64(op, a, b))]
    exec_i64_binop_trap: {
        k: [ExecInstr(NI64Bin(op)), ..],
        valstack: [ValI64(b), ValI64(a), _rest @ ..],
        status: Running(),
    } => {
        k: [Trap("integer divide by zero or overflow"), ..],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    // Integer conversions
    exec_i32_wrap_i64: {
        k: [ExecInstr(NI32WrapI64()), ..],
        valstack: [ValI64(v), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(Chop32(v)), ..rest],
        status: Running(),
    };

    exec_i64_extend_i32_s: {
        k: [ExecInstr(NI64ExtendI32S()), ..],
        valstack: [ValI32(v), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI64(Chop64(Signed32(v))), ..rest],
        status: Running(),
    };

    exec_i64_extend_i32_u: {
        k: [ExecInstr(NI64ExtendI32U()), ..],
        valstack: [ValI32(v), rest @ ..],
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI64(v), ..rest],
        status: Running(),
    };
}

// ---------------------------------------------------------------------------
// Rules for `call_indirect` / `EnterCoreFunc`
// ---------------------------------------------------------------------------

k::rules! {
    for WasmMachine;
    use CoreCallControl::*;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;

    // Uninitialized / null funcref in `call_indirect`
    #[k::requires(faddr < 0)]
    check_indirect_null: {
        k: [CheckIndirectCall(ValCtor::ValFuncRef(faddr), _, _), ..],
        status: Running(),
    } => {
        k: [Trap("uninitialized element"), ..],
        status: Running(),
    };

    // Valid non-tail `call_indirect` (full param & result value-type check)
    #[k::requires(
        faddr >= 0 && !is_tail
        && map::in_keys(faddr, fs) && k::is!(FuncInst, map::get(fs, faddr))
        && FuncTypeParams(FuncInstType(map::get(fs, faddr))).eq::<K>(FuncTypeParams(expected_ty))
        && FuncTypeResults(FuncInstType(map::get(fs, faddr))).eq::<K>(FuncTypeResults(expected_ty))
    )]
    check_indirect_ok: {
        k: [CheckIndirectCall(ValCtor::ValFuncRef(faddr), expected_ty, is_tail), ..],
        funcs: fs,
        status: Running(),
    } => {
        k: [CallCoreAddr(faddr), ..],
        funcs: fs,
        status: Running(),
    };

    // Valid tail `return_call_indirect` (full param & result value-type check)
    #[k::requires(
        faddr >= 0 && is_tail
        && map::in_keys(faddr, fs) && k::is!(FuncInst, map::get(fs, faddr))
        && FuncTypeParams(FuncInstType(map::get(fs, faddr))).eq::<K>(FuncTypeParams(expected_ty))
        && FuncTypeResults(FuncInstType(map::get(fs, faddr))).eq::<K>(FuncTypeResults(expected_ty))
    )]
    check_indirect_tail_ok: {
        k: [CheckIndirectCall(ValCtor::ValFuncRef(faddr), expected_ty, is_tail), ..],
        valstack: s,
        funcs: fs,
        status: Running(),
    } => {
        k: [TailCall(faddr, TakeStackVals(FuncTypeParamCount(expected_ty), s, ValListCtor::Nil())), ..],
        valstack: ValStackCtor::Empty(),
        funcs: fs,
        status: Running(),
    };

    // Type mismatch in `call_indirect` / `return_call_indirect`
    #[k::requires(faddr >= 0)]
    #[k::rule(owise)]
    check_indirect_type_mismatch: {
        k: [CheckIndirectCall(ValCtor::ValFuncRef(faddr), _, _), ..],
        funcs: fs,
        status: Running(),
    } => {
        k: [Trap("indirect call type mismatch"), ..],
        funcs: fs,
        status: Running(),
    };
}
