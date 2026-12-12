//! Canonical ABI operational semantics (synchronous MVP + UTF-8 + Resources).
//!
//! Direct port of `WebAssembly/component-model/design/mvp/canonical-abi/definitions.py`,
//! scoped to `string-encoding=utf8` and integer/compound/resource types (no floats,
//! no WASI 0.3 async `stream`/`future`).

use k::Term;
use k::builtin::{Bool, Bytes, Int, Map, bytes, int, map, string};

use crate::semantics::core::{CoreCallControl, MemFitsRange, MemReadSlice, MemWriteSlice};
use crate::semantics::elaborate::{
    AppendNormValTypes, NormFuncType, NormFuncTypeCtor, NormValType, NormValTypeCtor,
    NormValTypeList, NormValTypeListCtor,
};
use crate::semantics::{
    AppendValList, CanonOptRec, CanonOptRecCtor, Chop32, Chop64, CompFieldValCtor,
    CompFieldValList, CompFieldValListCtor, CompFuncInst, CompFuncInstCtor, CompInst, CompInstCtor,
    CompTypeList, CompTypeListCtor, CompTypeRec, CompTypeRecCtor, CompVal, CompValCtor,
    CompValList, CompValListCtor, DropStackVals, ExecControl, ExecControlCtor, ExecStatusCtor,
    FuncInstCtor, HandleEntry, HandleEntryCtor, HandlePool, IntList, IntListCtor, LendStack,
    LendStackCtor, MemInst, NamedCompTypeCtor, NamedCompTypeList, NamedCompTypeListCtor,
    NamedOptCompTypeCtor, NamedOptCompTypeList, NamedOptCompTypeListCtor, OptCompTypeRec,
    OptCompTypeRecCtor, OptCompValCtor, Pool, PushValList, ResInfo, ResInfoCtor, Signed32,
    Signed64, StrList, StrListCtor, TakeStackVals, TrapStopCtor, ValCtor, ValList, ValListCtor,
    ValStack, ValStackCtor, WasmMachine,
};

// ---------------------------------------------------------------------------
// Constants & Flat Core Types (definitions.py)
// ---------------------------------------------------------------------------

#[k::constant]
pub const MAX_FLAT_PARAMS: Int = 16;

#[k::constant]
pub const MAX_FLAT_RESULTS: Int = 1;

#[k::constant]
pub const MAX_STRING_BYTE_LENGTH: Int = 0x8000_0000;

k::sorts! {
    FlatType: k::KResult;
    FlatTypeList: k::KResult;
    // Result of allocating a handle (`(updated_inst, handle)`).
    HandleAllocRes: k::KResult;
    // Result of lifting an own/borrow handle (`(updated_inst, rep)` or error).
    HandleLiftRes: k::KResult;
}

#[k::constructors(sort = FlatType, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum FlatTypeCtor {
    #[k::syntax("#flatI32")] FlatI32(),
    #[k::syntax("#flatI64")] FlatI64(),
}

#[k::constructors(sort = FlatTypeList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum FlatTypeListCtor {
    #[k::syntax(".FlatTypeList")] Nil(),
    #[k::syntax("#ftcons({head}, {tail})")] Cons { head: FlatType, tail: FlatTypeList },
}

#[k::constructors(sort = HandleAllocRes, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum HandleAllocResCtor {
    #[k::syntax("#halloc({inst}, {handle})")] Alloc { inst: CompInst, handle: Int },
}

#[k::constructors(sort = HandleLiftRes, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum HandleLiftResCtor {
    #[k::syntax("#hliftOk({inst}, {rep}, {handle})")] Ok { inst: CompInst, rep: Int, handle: Int },
    #[k::syntax("#hliftErr({msg})")] Err { msg: string::String },
}

// ---------------------------------------------------------------------------
// Layout & Flattening Functions (definitions.py)
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn AlignTo(ptr: Term<Int>, alignment: Term<Int>) -> Term<Int> {
    if alignment <= 1 {
        ptr
    } else {
        int::div_euclid(ptr + alignment - 1, alignment) * alignment
    }
}

#[k::function(total, internal)]
pub fn DiscriminantByteSize(num_cases: Term<Int>) -> Term<Int> {
    if num_cases <= 256 {
        1
    } else if num_cases <= 65536 {
        2
    } else {
        4
    }
}

#[k::function(total, internal)]
pub fn StrListLen(xs: Term<StrList>) -> Term<Int>;

k::equations! {
    for StrListLen;
    use StrListCtor::*;
    sll_nil: Nil() => 0;
    sll_cons: Cons(_, t) => 1 + StrListLen(t);
}

#[k::function(total, internal)]
pub fn CompValListLen(xs: Term<CompValList>) -> Term<Int>;

k::equations! {
    for CompValListLen;
    use CompValListCtor::*;
    cvll_nil: Nil() => 0;
    cvll_cons: Cons(_, t) => 1 + CompValListLen(t);
}

#[k::function(total, internal)]
pub fn NamedOptCompTypeListLen(xs: Term<NamedOptCompTypeList>) -> Term<Int>;

k::equations! {
    for NamedOptCompTypeListLen;
    use NamedOptCompTypeListCtor::*;
    noctll_nil: Nil() => 0;
    noctll_cons: Cons(_, t) => 1 + NamedOptCompTypeListLen(t);
}

#[k::function(total, internal)]
pub fn NumFlagsWords(num_flags: Term<Int>) -> Term<Int> {
    if num_flags <= 0 {
        0
    } else {
        int::div_euclid(num_flags + 31, 32)
    }
}

#[k::function(total, internal)]
pub fn FlagsByteSize(num_flags: Term<Int>) -> Term<Int> {
    if num_flags <= 0 {
        0
    } else if num_flags <= 8 {
        1
    } else if num_flags <= 16 {
        2
    } else {
        4 * NumFlagsWords(num_flags)
    }
}

#[k::function(total, internal)]
pub fn FlagsAlign(num_flags: Term<Int>) -> Term<Int> {
    if num_flags <= 8 {
        1
    } else if num_flags <= 16 {
        2
    } else {
        4
    }
}

#[k::function(total, internal)]
pub fn CompTypeAlign(ty: Term<CompTypeRec>) -> Term<Int>;

k::equations! {
    for CompTypeAlign;
    use CompTypeRecCtor::*;

    cta_bool:   CTBool() => 1;
    cta_s8:     CTS8() => 1;
    cta_u8:     CTU8() => 1;
    cta_s16:    CTS16() => 2;
    cta_u16:    CTU16() => 2;
    cta_s32:    CTS32() => 4;
    cta_u32:    CTU32() => 4;
    cta_s64:    CTS64() => 8;
    cta_u64:    CTU64() => 8;
    cta_char:   CTChar() => 4;
    cta_str:    CTString() => 4;
    cta_list:   CTList(_) => 4;
    cta_own:    CTOwn(_) => 4;
    cta_borrow: CTBorrow(_) => 4;
    cta_rec:    CTRecord(fields) => NamedCompTypeListMaxAlign(fields, 1);
    cta_tup:    CTTuple(elems) => CompTypeListMaxAlign(elems, 1);
    cta_var:    CTVariant(cases) =>
        int::max(
            DiscriminantByteSize(NamedOptCompTypeListLen(cases)),
            NamedOptCompTypeListMaxAlign(cases, 1),
        );
    cta_enum:   CTEnum(names) => DiscriminantByteSize(StrListLen(names));
    cta_opt:    CTOption(inner) => int::max(1, CompTypeAlign(inner));
    cta_res:    CTResult(ok, err) => int::max(1, int::max(OptCompTypeAlign(ok), OptCompTypeAlign(err)));
    cta_flags:  CTFlags(names) => FlagsAlign(StrListLen(names));
    #[k::equation(owise)]
    cta_other:  _ => 1;
}

#[k::function(total, internal)]
pub fn OptCompTypeAlign(ty: Term<OptCompTypeRec>) -> Term<Int>;

k::equations! {
    for OptCompTypeAlign;
    octa_none: OptCompTypeRecCtor::None() => 1;
    octa_some: OptCompTypeRecCtor::Some(t) => CompTypeAlign(t);
}

#[k::function(total, internal)]
pub fn OptCompTypeSize(ty: Term<OptCompTypeRec>) -> Term<Int>;

k::equations! {
    for OptCompTypeSize;
    octs_none: OptCompTypeRecCtor::None() => 0;
    octs_some: OptCompTypeRecCtor::Some(t) => CompTypeSize(t);
}

#[k::function(total, internal)]
pub fn NamedCompTypeListMaxAlign(fs: Term<NamedCompTypeList>, acc: Term<Int>) -> Term<Int>;

k::equations! {
    for NamedCompTypeListMaxAlign;
    use NamedCompTypeListCtor::*;
    nctlma_nil:  (Nil(), acc) => acc;
    nctlma_cons: (Cons(NamedCompTypeCtor::Entry(_, t), rest), acc) =>
        NamedCompTypeListMaxAlign(rest, int::max(acc, CompTypeAlign(t)));
}

#[k::function(total, internal)]
pub fn CompTypeListMaxAlign(ts: Term<CompTypeList>, acc: Term<Int>) -> Term<Int>;

k::equations! {
    for CompTypeListMaxAlign;
    use CompTypeListCtor::*;
    ctlma_nil:  (Nil(), acc) => acc;
    ctlma_cons: (Cons(t, rest), acc) => CompTypeListMaxAlign(rest, int::max(acc, CompTypeAlign(t)));
}

#[k::function(total, internal)]
pub fn NamedOptCompTypeListMaxAlign(cs: Term<NamedOptCompTypeList>, acc: Term<Int>) -> Term<Int>;

k::equations! {
    for NamedOptCompTypeListMaxAlign;
    use NamedOptCompTypeListCtor::*;
    noctlma_nil:  (Nil(), acc) => acc;
    noctlma_cons: (Cons(NamedOptCompTypeCtor::Entry(_, ot), rest), acc) =>
        NamedOptCompTypeListMaxAlign(rest, int::max(acc, OptCompTypeAlign(ot)));
}

#[k::function(total, internal)]
pub fn NamedOptCompTypeListMaxSize(cs: Term<NamedOptCompTypeList>, acc: Term<Int>) -> Term<Int>;

k::equations! {
    for NamedOptCompTypeListMaxSize;
    use NamedOptCompTypeListCtor::*;
    noctlms_nil:  (Nil(), acc) => acc;
    noctlms_cons: (Cons(NamedOptCompTypeCtor::Entry(_, ot), rest), acc) =>
        NamedOptCompTypeListMaxSize(rest, int::max(acc, OptCompTypeSize(ot)));
}

#[k::function(total, internal)]
pub fn NamedCompTypeListSize(fs: Term<NamedCompTypeList>, off: Term<Int>) -> Term<Int>;

k::equations! {
    for NamedCompTypeListSize;
    use NamedCompTypeListCtor::*;
    nctls_nil:  (Nil(), off) => off;
    nctls_cons: (Cons(NamedCompTypeCtor::Entry(_, t), rest), off) =>
        NamedCompTypeListSize(rest, AlignTo(off, CompTypeAlign(t)) + CompTypeSize(t));
}

#[k::function(total, internal)]
pub fn CompTypeListSize(ts: Term<CompTypeList>, off: Term<Int>) -> Term<Int>;

k::equations! {
    for CompTypeListSize;
    use CompTypeListCtor::*;
    ctls_nil:  (Nil(), off) => off;
    ctls_cons: (Cons(t, rest), off) =>
        CompTypeListSize(rest, AlignTo(off, CompTypeAlign(t)) + CompTypeSize(t));
}

#[k::function(total, internal)]
pub fn CompTypeSize(ty: Term<CompTypeRec>) -> Term<Int>;

k::equations! {
    for CompTypeSize;
    use CompTypeRecCtor::*;

    cts_bool:   CTBool() => 1;
    cts_s8:     CTS8() => 1;
    cts_u8:     CTU8() => 1;
    cts_s16:    CTS16() => 2;
    cts_u16:    CTU16() => 2;
    cts_s32:    CTS32() => 4;
    cts_u32:    CTU32() => 4;
    cts_s64:    CTS64() => 8;
    cts_u64:    CTU64() => 8;
    cts_char:   CTChar() => 4;
    cts_str:    CTString() => 8;
    cts_list:   CTList(_) => 8;
    cts_own:    CTOwn(_) => 4;
    cts_borrow: CTBorrow(_) => 4;
    cts_rec:    CTRecord(fields) =>
        AlignTo(NamedCompTypeListSize(fields, 0), NamedCompTypeListMaxAlign(fields, 1));
    cts_tup:    CTTuple(elems) =>
        AlignTo(CompTypeListSize(elems, 0), CompTypeListMaxAlign(elems, 1));
    cts_var:    CTVariant(cases) =>
        AlignTo(
            AlignTo(
                DiscriminantByteSize(NamedOptCompTypeListLen(cases)),
                NamedOptCompTypeListMaxAlign(cases, 1),
            ) + NamedOptCompTypeListMaxSize(cases, 0),
            CompTypeAlign(CTVariant(cases)),
        );
    cts_enum:   CTEnum(names) => DiscriminantByteSize(StrListLen(names));
    cts_opt:    CTOption(inner) =>
        AlignTo(AlignTo(1, CompTypeAlign(inner)) + CompTypeSize(inner), CompTypeAlign(CTOption(inner)));
    cts_res:    CTResult(ok, err) =>
        AlignTo(
            AlignTo(1, int::max(OptCompTypeAlign(ok), OptCompTypeAlign(err)))
                + int::max(OptCompTypeSize(ok), OptCompTypeSize(err)),
            CompTypeAlign(CTResult(ok, err)),
        );
    cts_flags:  CTFlags(names) => FlagsByteSize(StrListLen(names));
    #[k::equation(owise)]
    cts_other:  _ => 0;
}

// -- Flattening --

#[k::function(total, internal)]
pub fn FlatTypeListLen(fs: Term<FlatTypeList>) -> Term<Int>;

k::equations! {
    for FlatTypeListLen;
    use FlatTypeListCtor::*;
    ftll_nil: Nil() => 0;
    ftll_cons: Cons(_, t) => 1 + FlatTypeListLen(t);
}

#[k::function(total, internal)]
pub fn AppendFlatTypes(a: Term<FlatTypeList>, b: Term<FlatTypeList>) -> Term<FlatTypeList>;

k::equations! {
    for AppendFlatTypes;
    use FlatTypeListCtor::*;
    aft_nil:  (Nil(), b) => b;
    aft_cons: (Cons(h, t), b) => Cons(h, AppendFlatTypes(t, b));
}

#[k::function(total, internal)]
pub fn RepeatFlatI32(n: Term<Int>) -> Term<FlatTypeList> {
    if n <= 0 {
        FlatTypeListCtor::Nil()
    } else {
        FlatTypeListCtor::Cons(FlatTypeCtor::FlatI32(), RepeatFlatI32(n - 1))
    }
}

#[k::function(total, internal)]
pub fn JoinFlatType(a: Term<FlatType>, b: Term<FlatType>) -> Term<FlatType>;

k::equations! {
    for JoinFlatType;
    use FlatTypeCtor::*;
    jft_32_32: (FlatI32(), FlatI32()) => FlatI32();
    #[k::equation(owise)]
    jft_64: (_, _) => FlatI64();
}

#[k::function(total, internal)]
pub fn JoinFlatTypeLists(a: Term<FlatTypeList>, b: Term<FlatTypeList>) -> Term<FlatTypeList>;

k::equations! {
    for JoinFlatTypeLists;
    use FlatTypeListCtor::*;
    jftl_nil_a: (Nil(), b) => b;
    jftl_nil_b: (a, Nil()) => a;
    jftl_cons:  (Cons(ha, ta), Cons(hb, tb)) => Cons(JoinFlatType(ha, hb), JoinFlatTypeLists(ta, tb));
}

#[k::function(total, internal)]
pub fn FlattenCompType(ty: Term<CompTypeRec>) -> Term<FlatTypeList>;

k::equations! {
    for FlattenCompType;
    use CompTypeRecCtor::*;
    use FlatTypeCtor::*;
    use FlatTypeListCtor::*;

    fct_bool:   CTBool() => Cons(FlatI32(), Nil());
    fct_s8:     CTS8() => Cons(FlatI32(), Nil());
    fct_u8:     CTU8() => Cons(FlatI32(), Nil());
    fct_s16:    CTS16() => Cons(FlatI32(), Nil());
    fct_u16:    CTU16() => Cons(FlatI32(), Nil());
    fct_s32:    CTS32() => Cons(FlatI32(), Nil());
    fct_u32:    CTU32() => Cons(FlatI32(), Nil());
    fct_s64:    CTS64() => Cons(FlatI64(), Nil());
    fct_u64:    CTU64() => Cons(FlatI64(), Nil());
    fct_char:   CTChar() => Cons(FlatI32(), Nil());
    fct_str:    CTString() => Cons(FlatI32(), Cons(FlatI32(), Nil()));
    fct_list:   CTList(_) => Cons(FlatI32(), Cons(FlatI32(), Nil()));
    fct_own:    CTOwn(_) => Cons(FlatI32(), Nil());
    fct_borrow: CTBorrow(_) => Cons(FlatI32(), Nil());
    fct_enum:   CTEnum(_) => Cons(FlatI32(), Nil());
    fct_flags:  CTFlags(names) => RepeatFlatI32(NumFlagsWords(StrListLen(names)));
    fct_rec:    CTRecord(fields) => FlattenNamedCompTypeList(fields);
    fct_tup:    CTTuple(elems) => FlattenCompTypeList(elems);
    fct_opt:    CTOption(inner) => Cons(FlatI32(), FlattenCompType(inner));
    fct_res:    CTResult(ok, err) => Cons(FlatI32(), JoinFlatTypeLists(FlattenOptCompType(ok), FlattenOptCompType(err)));
    fct_var:    CTVariant(cases) => Cons(FlatI32(), FlattenVariantPayloads(cases));
    #[k::equation(owise)]
    fct_other:  _ => Nil();
}

#[k::function(total, internal)]
pub fn FlattenOptCompType(ot: Term<OptCompTypeRec>) -> Term<FlatTypeList>;

k::equations! {
    for FlattenOptCompType;
    foct_none: OptCompTypeRecCtor::None() => FlatTypeListCtor::Nil();
    foct_some: OptCompTypeRecCtor::Some(t) => FlattenCompType(t);
}

#[k::function(total, internal)]
pub fn FlattenVariantPayloads(cases: Term<NamedOptCompTypeList>) -> Term<FlatTypeList>;

k::equations! {
    for FlattenVariantPayloads;
    use NamedOptCompTypeListCtor::*;
    fvp_nil:  Nil() => FlatTypeListCtor::Nil();
    fvp_cons: Cons(NamedOptCompTypeCtor::Entry(_, ot), rest) =>
        JoinFlatTypeLists(FlattenOptCompType(ot), FlattenVariantPayloads(rest));
}

#[k::function(total, internal)]
pub fn FlattenNamedCompTypeList(fs: Term<NamedCompTypeList>) -> Term<FlatTypeList>;

k::equations! {
    for FlattenNamedCompTypeList;
    use NamedCompTypeListCtor::*;
    fnctl_nil:  Nil() => FlatTypeListCtor::Nil();
    fnctl_cons: Cons(NamedCompTypeCtor::Entry(_, t), rest) =>
        AppendFlatTypes(FlattenCompType(t), FlattenNamedCompTypeList(rest));
}

#[k::function(total, internal)]
pub fn FlattenCompTypeList(ts: Term<CompTypeList>) -> Term<FlatTypeList>;

k::equations! {
    for FlattenCompTypeList;
    use CompTypeListCtor::*;
    fctl_nil:  Nil() => FlatTypeListCtor::Nil();
    fctl_cons: Cons(t, rest) => AppendFlatTypes(FlattenCompType(t), FlattenCompTypeList(rest));
}

#[k::function(total, internal)]
pub fn NamedCompTypesToList(fs: Term<NamedCompTypeList>) -> Term<CompTypeList>;

k::equations! {
    for NamedCompTypesToList;
    use NamedCompTypeListCtor::*;
    ncttl_nil:  Nil() => CompTypeListCtor::Nil();
    ncttl_cons: Cons(NamedCompTypeCtor::Entry(_, t), rest) =>
        CompTypeListCtor::Cons(t, NamedCompTypesToList(rest));
}

// ---------------------------------------------------------------------------
// Validation, Coercion, Record/Variant/Flags & Handle Table Helpers
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn IsValidChar(cp: Term<Int>) -> Term<Bool> {
    cp >= 0 && cp <= 0x10FFFF && !(cp >= 0xD800 && cp <= 0xDFFF)
}

#[k::function(total, assumed = "idx strictly increases toward len", internal)]
pub fn IsValidUtf8At(bs: Term<Bytes>, idx: Term<Int>, len: Term<Int>) -> Term<Bool> {
    if idx >= len {
        true
    } else {
        IsValidUtf8Byte(bs, idx, len, bytes::get(bs, idx))
    }
}

#[k::function(
    total,
    assumed = "bytes::get bounds guarded by idx + k <= len",
    underspecified = "requires 0 <= idx <= len <= bytes::length(bs)",
    internal
)]
pub fn IsValidUtf8Byte(
    bs: Term<Bytes>,
    idx: Term<Int>,
    len: Term<Int>,
    b0: Term<Int>,
) -> Term<Bool> {
    if b0 < 0x80 {
        IsValidUtf8At(bs, idx + 1, len)
    } else if b0 >= 0xC2 && b0 <= 0xDF {
        if idx + 2 <= len {
            if bytes::get(bs, idx + 1) >= 0x80 && bytes::get(bs, idx + 1) <= 0xBF {
                IsValidUtf8At(bs, idx + 2, len)
            } else {
                false
            }
        } else {
            false
        }
    } else if b0 >= 0xE0 && b0 <= 0xEF {
        if idx + 3 <= len {
            IsValidUtf83(
                bs,
                idx,
                len,
                b0,
                bytes::get(bs, idx + 1),
                bytes::get(bs, idx + 2),
            )
        } else {
            false
        }
    } else if b0 >= 0xF0 && b0 <= 0xF4 {
        if idx + 4 <= len {
            IsValidUtf84(
                bs,
                idx,
                len,
                b0,
                bytes::get(bs, idx + 1),
                bytes::get(bs, idx + 2),
                bytes::get(bs, idx + 3),
            )
        } else {
            false
        }
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn IsValidUtf83(
    bs: Term<Bytes>,
    idx: Term<Int>,
    len: Term<Int>,
    b0: Term<Int>,
    b1: Term<Int>,
    b2: Term<Int>,
) -> Term<Bool> {
    if b2 < 0x80 || b2 > 0xBF {
        false
    } else if b0 == 0xE0 {
        if b1 >= 0xA0 && b1 <= 0xBF {
            IsValidUtf8At(bs, idx + 3, len)
        } else {
            false
        }
    } else if b0 == 0xED {
        if b1 >= 0x80 && b1 <= 0x9F {
            IsValidUtf8At(bs, idx + 3, len)
        } else {
            false
        }
    } else if b1 >= 0x80 && b1 <= 0xBF {
        IsValidUtf8At(bs, idx + 3, len)
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn IsValidUtf84(
    bs: Term<Bytes>,
    idx: Term<Int>,
    len: Term<Int>,
    b0: Term<Int>,
    b1: Term<Int>,
    b2: Term<Int>,
    b3: Term<Int>,
) -> Term<Bool> {
    if b2 < 0x80 || b2 > 0xBF || b3 < 0x80 || b3 > 0xBF {
        false
    } else if b0 == 0xF0 {
        if b1 >= 0x90 && b1 <= 0xBF {
            IsValidUtf8At(bs, idx + 4, len)
        } else {
            false
        }
    } else if b0 == 0xF4 {
        if b1 >= 0x80 && b1 <= 0x8F {
            IsValidUtf8At(bs, idx + 4, len)
        } else {
            false
        }
    } else if b1 >= 0x80 && b1 <= 0xBF {
        IsValidUtf8At(bs, idx + 4, len)
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn IsValidUtf8(bs: Term<Bytes>) -> Term<Bool> {
    IsValidUtf8At(bs, 0, bytes::length(bs))
}

#[k::function(total, internal)]
pub fn LookupRecordFieldVal(
    fields: Term<CompFieldValList>,
    name: Term<string::String>,
) -> Term<CompVal>;

k::equations! {
    for LookupRecordFieldVal;
    use CompFieldValListCtor::*;

    #[k::requires(n == name)]
    lrfv_hit: (Cons(CompFieldValCtor::Field(n, v), _), name) => v;
    #[k::requires(n != name)]
    lrfv_miss: (Cons(CompFieldValCtor::Field(n, _), rest), name) => LookupRecordFieldVal(rest, name);
    #[k::equation(owise)]
    lrfv_nil: (_, _) => CompValCtor::CVU32(0);
}

#[k::function(total, internal)]
pub fn StrListIndexOf(
    names: Term<StrList>,
    target: Term<string::String>,
    idx: Term<Int>,
) -> Term<Int>;

k::equations! {
    for StrListIndexOf;
    use StrListCtor::*;

    #[k::requires(h == target)]
    slio_hit: (Cons(h, _), target, idx) => idx;
    #[k::requires(h != target)]
    slio_miss: (Cons(h, t), target, idx) => StrListIndexOf(t, target, idx + 1);
    #[k::equation(owise)]
    slio_nil: (_, _, _) => -1;
}

#[k::function(total, internal)]
pub fn StrListGet(names: Term<StrList>, idx: Term<Int>) -> Term<string::String>;

k::equations! {
    for StrListGet;
    use StrListCtor::*;

    slg_zero: (Cons(h, _), 0) => h;
    #[k::requires(idx > 0)]
    slg_succ: (Cons(_, t), idx) => StrListGet(t, idx - 1);
    #[k::equation(owise)]
    slg_oob: (_, _) => "";
}

#[k::function(total, internal)]
pub fn StrListContains(names: Term<StrList>, target: Term<string::String>) -> Term<Bool> {
    StrListIndexOf(names, target, 0) >= 0
}

#[k::function(total, internal)]
pub fn VariantCaseIndex(
    cases: Term<NamedOptCompTypeList>,
    target: Term<string::String>,
    idx: Term<Int>,
) -> Term<Int>;

k::equations! {
    for VariantCaseIndex;
    use NamedOptCompTypeListCtor::*;

    #[k::requires(n == target)]
    vci_hit: (Cons(NamedOptCompTypeCtor::Entry(n, _), _), target, idx) => idx;
    #[k::requires(n != target)]
    vci_miss: (Cons(NamedOptCompTypeCtor::Entry(n, _), rest), target, idx) =>
        VariantCaseIndex(rest, target, idx + 1);
    #[k::equation(owise)]
    vci_nil: (_, _, _) => -1;
}

#[k::function(total, internal)]
pub fn VariantCaseNameAt(cases: Term<NamedOptCompTypeList>, idx: Term<Int>)
-> Term<string::String>;

k::equations! {
    for VariantCaseNameAt;
    use NamedOptCompTypeListCtor::*;

    vcna_zero: (Cons(NamedOptCompTypeCtor::Entry(n, _), _), 0) => n;
    #[k::requires(idx > 0)]
    vcna_succ: (Cons(_, rest), idx) => VariantCaseNameAt(rest, idx - 1);
    #[k::equation(owise)]
    vcna_oob: (_, _) => "";
}

#[k::function(total, internal)]
pub fn VariantCaseTypeAt(cases: Term<NamedOptCompTypeList>, idx: Term<Int>)
-> Term<OptCompTypeRec>;

k::equations! {
    for VariantCaseTypeAt;
    use NamedOptCompTypeListCtor::*;

    vcta_zero: (Cons(NamedOptCompTypeCtor::Entry(_, ot), _), 0) => ot;
    #[k::requires(idx > 0)]
    vcta_succ: (Cons(_, rest), idx) => VariantCaseTypeAt(rest, idx - 1);
    #[k::equation(owise)]
    vcta_oob: (_, _) => OptCompTypeRecCtor::None();
}

#[k::function(total, internal)]
pub fn PackFlagsBits(
    all_names: Term<StrList>,
    set_names: Term<StrList>,
    bit_idx: Term<Int>,
    acc: Term<Int>,
) -> Term<Int>;

k::equations! {
    for PackFlagsBits;
    use StrListCtor::*;

    pfb_nil: (Nil(), _, _, acc) => acc;
    #[k::requires(StrListContains(set_names, h))]
    pfb_set: (Cons(h, t), set_names, bit_idx, acc) =>
        PackFlagsBits(t, set_names, bit_idx + 1, int::bit_or(acc, int::shift_left(1, int::max(bit_idx, 0))));
    #[k::requires(!StrListContains(set_names, h))]
    pfb_clear: (Cons(h, t), set_names, bit_idx, acc) =>
        PackFlagsBits(t, set_names, bit_idx + 1, acc);
}

#[k::function(total, internal)]
pub fn UnpackFlagsBits(
    all_names: Term<StrList>,
    bits: Term<Int>,
    bit_idx: Term<Int>,
) -> Term<StrList>;

k::equations! {
    for UnpackFlagsBits;
    use StrListCtor::*;

    ufb_nil: (Nil(), _, _) => Nil();
    #[k::requires(bit_idx >= 0 && int::bit_and(int::shift_right(bits, bit_idx), 1) != 0)]
    ufb_set: (Cons(h, t), bits, bit_idx) => Cons(h, UnpackFlagsBits(t, bits, bit_idx + 1));
    #[k::requires(bit_idx >= 0 && int::bit_and(int::shift_right(bits, bit_idx), 1) == 0)]
    ufb_clear: (Cons(_, t), bits, bit_idx) => UnpackFlagsBits(t, bits, bit_idx + 1);
    #[k::equation(owise)]
    ufb_other: (_, _, _) => Nil();
}

#[k::function(total, internal)]
pub fn SplitFlagsWords(bits: Term<Int>, n_words: Term<Int>) -> Term<ValList> {
    if n_words <= 0 {
        ValListCtor::Nil()
    } else {
        ValListCtor::Cons(
            ValCtor::ValI32(Chop32(bits)),
            SplitFlagsWords(int::shift_right(bits, 32), n_words - 1),
        )
    }
}

#[k::function(total, internal)]
pub fn JoinFlagsWords(
    vals: Term<ValList>,
    n_words: Term<Int>,
    shift: Term<Int>,
    acc: Term<Int>,
) -> Term<Int>;

k::equations! {
    for JoinFlagsWords;
    use ValListCtor::*;

    #[k::requires(n_words <= 0)]
    jfw_done: (_, n_words, _, acc) => acc;
    #[k::requires(n_words > 0 && shift >= 0)]
    jfw_step: (Cons(ValCtor::ValI32(w), rest), n_words, shift, acc) =>
        JoinFlagsWords(rest, n_words - 1, shift + 32, int::bit_or(acc, int::shift_left(Chop32(w), shift)));
    #[k::equation(owise)]
    jfw_other: (_, _, _, acc) => acc;
}

#[k::function(total, internal)]
pub fn ValListTake(n: Term<Int>, vs: Term<ValList>) -> Term<ValList>;

k::equations! {
    for ValListTake;
    use ValListCtor::*;

    #[k::requires(n <= 0)]
    vlt_zero: (n, _) => Nil();
    #[k::requires(n > 0)]
    vlt_step: (n, Cons(h, t)) => Cons(h, ValListTake(n - 1, t));
    #[k::equation(owise)]
    vlt_nil: (_, _) => Nil();
}

#[k::function(total, internal)]
pub fn ValListDrop(n: Term<Int>, vs: Term<ValList>) -> Term<ValList>;

k::equations! {
    for ValListDrop;
    use ValListCtor::*;

    #[k::requires(n <= 0)]
    vld_zero: (n, vs) => vs;
    #[k::requires(n > 0)]
    vld_step: (n, Cons(_, t)) => ValListDrop(n - 1, t);
    #[k::equation(owise)]
    vld_nil: (_, _) => Nil();
}

#[k::function(total, internal)]
pub fn CoerceLowerFlat(vs: Term<ValList>, target_tys: Term<FlatTypeList>) -> Term<ValList>;

k::equations! {
    for CoerceLowerFlat;
    use FlatTypeCtor::*;
    use FlatTypeListCtor::*;
    use ValCtor::*;

    clf_done:     (_, Nil()) => ValListCtor::Nil();
    clf_pad_32:   (ValListCtor::Nil(), Cons(FlatI32(), rest)) =>
        ValListCtor::Cons(ValI32(0), CoerceLowerFlat(ValListCtor::Nil(), rest));
    clf_pad_64:   (ValListCtor::Nil(), Cons(FlatI64(), rest)) =>
        ValListCtor::Cons(ValI64(0), CoerceLowerFlat(ValListCtor::Nil(), rest));
    clf_32_to_64: (ValListCtor::Cons(ValI32(x), vt), Cons(FlatI64(), tt)) =>
        ValListCtor::Cons(ValI64(Chop32(x)), CoerceLowerFlat(vt, tt));
    #[k::equation(owise)]
    clf_keep:     (ValListCtor::Cons(v, vt), Cons(_, tt)) =>
        ValListCtor::Cons(v, CoerceLowerFlat(vt, tt));
}

#[k::function(total, internal)]
pub fn CoerceLiftFlat(vs: Term<ValList>, case_tys: Term<FlatTypeList>) -> Term<ValList>;

k::equations! {
    for CoerceLiftFlat;
    use FlatTypeCtor::*;
    use FlatTypeListCtor::*;
    use ValCtor::*;

    clif_done:     (_, Nil()) => ValListCtor::Nil();
    clif_nil:      (ValListCtor::Nil(), Cons(_, _)) => ValListCtor::Nil();
    clif_64_to_32: (ValListCtor::Cons(ValI64(x), vt), Cons(FlatI32(), tt)) =>
        ValListCtor::Cons(ValI32(Chop32(x)), CoerceLiftFlat(vt, tt));
    #[k::equation(owise)]
    clif_keep:     (ValListCtor::Cons(v, vt), Cons(_, tt)) =>
        ValListCtor::Cons(v, CoerceLiftFlat(vt, tt));
}

#[k::function(total, internal)]
pub fn AppendCompValList(a: Term<CompValList>, b: Term<CompValList>) -> Term<CompValList>;

k::equations! {
    for AppendCompValList;
    use CompValListCtor::*;
    acvl_nil:  (Nil(), b) => b;
    acvl_cons: (Cons(h, t), b) => Cons(h, AppendCompValList(t, b));
}

#[k::function(total, internal)]
pub fn AppendCompFieldValList(
    a: Term<CompFieldValList>,
    b: Term<CompFieldValList>,
) -> Term<CompFieldValList>;

k::equations! {
    for AppendCompFieldValList;
    use CompFieldValListCtor::*;
    acfvl_nil:  (Nil(), b) => b;
    acfvl_cons: (Cons(h, t), b) => Cons(h, AppendCompFieldValList(t, b));
}

// -- CompInst & HandleTable helpers --

#[k::function(total, internal)]
pub fn CompInstMayEnter(ci: Term<CompInst>) -> Term<Bool>;

k::equations! {
    for CompInstMayEnter;
    cime: CompInstCtor::CompInst(_, _, _, me, _) => me;
}

#[k::function(total, internal)]
pub fn CompInstMayLeave(ci: Term<CompInst>) -> Term<Bool>;

k::equations! {
    for CompInstMayLeave;
    ciml: CompInstCtor::CompInst(_, _, _, _, ml) => ml;
}

#[k::function(total, internal)]
pub fn CompInstSetMayEnter(ci: Term<CompInst>, me: Term<Bool>) -> Term<CompInst>;

k::equations! {
    for CompInstSetMayEnter;
    cisme: (CompInstCtor::CompInst(ex, hs, nh, _, ml), me) => CompInstCtor::CompInst(ex, hs, nh, me, ml);
}

#[k::function(total, internal)]
pub fn CompInstSetMayLeave(ci: Term<CompInst>, ml: Term<Bool>) -> Term<CompInst>;

k::equations! {
    for CompInstSetMayLeave;
    cisml: (CompInstCtor::CompInst(ex, hs, nh, me, _), ml) => CompInstCtor::CompInst(ex, hs, nh, me, ml);
}

#[k::function(total, internal)]
pub fn AllocHandle(
    ci: Term<CompInst>,
    rep: Term<Int>,
    is_own: Term<Bool>,
    res_id: Term<Int>,
) -> Term<HandleAllocRes>;

k::equations! {
    for AllocHandle;
    fresh_handle: (CompInstCtor::CompInst(ex, hs, Pool::Slots(n, IntListCtor::Nil(), b), me, ml), rep, own, rid) =>
        HandleAllocResCtor::Alloc(CompInstCtor::CompInst(ex,
            map::update(hs, n, HandleEntryCtor::HandleEntry(rep, own, 0, rid)),
            Pool::Slots(n + 1, IntListCtor::Nil(), b + BorrowDelta(own)), me, ml), n);
    reuse_handle: (CompInstCtor::CompInst(ex, hs, Pool::Slots(n, IntListCtor::Cons(h, rest), b), me, ml), rep, own, rid) =>
        HandleAllocResCtor::Alloc(CompInstCtor::CompInst(ex,
            map::update(hs, h, HandleEntryCtor::HandleEntry(rep, own, 0, rid)),
            Pool::Slots(n, rest, b + BorrowDelta(own)), me, ml), h);
}

#[k::function(total, internal)]
pub fn BorrowDelta(own: Term<Bool>) -> Term<Int> {
    if own { 0 } else { 1 }
}

#[k::function(total, internal)]
pub fn ReleaseSlot(pool: Term<HandlePool>, h: Term<Int>, own: Term<Bool>) -> Term<HandlePool>;

k::equations! {
    for ReleaseSlot;
    free_handle: (Pool::Slots(n, free, b), h, own) =>
        Pool::Slots(n, IntListCtor::Cons(h, free), b - BorrowDelta(own));
}

#[k::function(total, internal)]
pub fn HandleAllocInst(r: Term<HandleAllocRes>) -> Term<CompInst>;

k::equations! {
    for HandleAllocInst;
    hai: HandleAllocResCtor::Alloc(ci, _) => ci;
}

#[k::function(total, internal)]
pub fn HandleAllocIdx(r: Term<HandleAllocRes>) -> Term<Int>;

k::equations! {
    for HandleAllocIdx;
    haidx: HandleAllocResCtor::Alloc(_, h) => h;
}

#[k::function(total, internal)]
pub fn LiftOwnHandle(
    ci: Term<CompInst>,
    h: Term<Int>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes>;

k::equations! {
    for LiftOwnHandle;
    loh: (CompInstCtor::CompInst(ex, hs, nh, me, ml), h, expected_res) =>
        LiftOwnHandleLookup(ex, hs, nh, me, ml, h, expected_res);
}

#[k::function(total, internal)]
pub fn LiftOwnHandleLookup(
    ex: Term<Map<string::String, crate::semantics::CompExternVal>>,
    hs: Term<Map<Int, HandleEntry>>,
    nh: Term<HandlePool>,
    me: Term<Bool>,
    ml: Term<Bool>,
    h: Term<Int>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes>;

k::equations! {
    for LiftOwnHandleLookup;
    #[k::requires(map::in_keys(h, hs) && k::is!(HandleEntry, map::get(hs, h)))]
    lohl_hit: (ex, hs, nh, me, ml, h, expected_res) =>
        LiftOwnHandleEntry(ex, hs, nh, me, ml, h, map::get(hs, h), expected_res);
    #[k::equation(owise)]
    lohl_miss: (_, _, _, _, _, _, _) => HandleLiftResCtor::Err("unknown resource handle");
}

#[k::function(total, internal)]
pub fn LiftOwnHandleEntry(
    ex: Term<Map<string::String, crate::semantics::CompExternVal>>,
    hs: Term<Map<Int, HandleEntry>>,
    nh: Term<HandlePool>,
    me: Term<Bool>,
    ml: Term<Bool>,
    h: Term<Int>,
    entry: Term<HandleEntry>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes>;

k::equations! {
    for LiftOwnHandleEntry;
    lohe: (ex, hs, nh, me, ml, h, HandleEntryCtor::HandleEntry(rep, is_own, lc, rid), expected_res) =>
        LiftOwnHandleCheck(ex, hs, nh, me, ml, h, rep, is_own, lc, rid, expected_res);
}

#[k::function(total, internal)]
pub fn LiftOwnHandleCheck(
    ex: Term<Map<string::String, crate::semantics::CompExternVal>>,
    hs: Term<Map<Int, HandleEntry>>,
    nh: Term<HandlePool>,
    me: Term<Bool>,
    ml: Term<Bool>,
    h: Term<Int>,
    rep: Term<Int>,
    is_own: Term<Bool>,
    lc: Term<Int>,
    rid: Term<Int>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes> {
    if rid != expected_res {
        HandleLiftResCtor::Err("resource type mismatch")
    } else if !is_own {
        HandleLiftResCtor::Err("cannot lift own from borrowed handle")
    } else if lc != 0 {
        HandleLiftResCtor::Err("cannot lift own while handle is lent")
    } else {
        HandleLiftResCtor::Ok(
            CompInstCtor::CompInst(ex, map::remove(hs, h), ReleaseSlot(nh, h, true), me, ml),
            rep,
            h,
        )
    }
}

#[k::function(total, internal)]
pub fn LiftBorrowHandle(
    ci: Term<CompInst>,
    h: Term<Int>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes>;

k::equations! {
    for LiftBorrowHandle;
    lbh: (CompInstCtor::CompInst(ex, hs, nh, me, ml), h, expected_res) =>
        LiftBorrowHandleLookup(ex, hs, nh, me, ml, h, expected_res);
}

#[k::function(total, internal)]
pub fn LiftBorrowHandleLookup(
    ex: Term<Map<string::String, crate::semantics::CompExternVal>>,
    hs: Term<Map<Int, HandleEntry>>,
    nh: Term<HandlePool>,
    me: Term<Bool>,
    ml: Term<Bool>,
    h: Term<Int>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes>;

k::equations! {
    for LiftBorrowHandleLookup;
    #[k::requires(map::in_keys(h, hs) && k::is!(HandleEntry, map::get(hs, h)))]
    lbhl_hit: (ex, hs, nh, me, ml, h, expected_res) =>
        LiftBorrowHandleEntry(ex, hs, nh, me, ml, h, map::get(hs, h), expected_res);
    #[k::equation(owise)]
    lbhl_miss: (_, _, _, _, _, _, _) => HandleLiftResCtor::Err("unknown resource handle");
}

#[k::function(total, internal)]
pub fn LiftBorrowHandleEntry(
    ex: Term<Map<string::String, crate::semantics::CompExternVal>>,
    hs: Term<Map<Int, HandleEntry>>,
    nh: Term<HandlePool>,
    me: Term<Bool>,
    ml: Term<Bool>,
    h: Term<Int>,
    entry: Term<HandleEntry>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes>;

k::equations! {
    for LiftBorrowHandleEntry;
    lbhe: (ex, hs, nh, me, ml, h, HandleEntryCtor::HandleEntry(rep, is_own, lc, rid), expected_res) =>
        LiftBorrowHandleCheck(ex, hs, nh, me, ml, h, rep, is_own, lc, rid, expected_res);
}

#[k::function(total, internal)]
pub fn LiftBorrowHandleCheck(
    ex: Term<Map<string::String, crate::semantics::CompExternVal>>,
    hs: Term<Map<Int, HandleEntry>>,
    nh: Term<HandlePool>,
    me: Term<Bool>,
    ml: Term<Bool>,
    h: Term<Int>,
    rep: Term<Int>,
    is_own: Term<Bool>,
    lc: Term<Int>,
    rid: Term<Int>,
    expected_res: Term<Int>,
) -> Term<HandleLiftRes> {
    if rid != expected_res {
        HandleLiftResCtor::Err("resource type mismatch")
    } else {
        HandleLiftResCtor::Ok(
            CompInstCtor::CompInst(
                ex,
                map::update(
                    hs,
                    h,
                    HandleEntryCtor::HandleEntry(rep, is_own, lc + 1, rid),
                ),
                nh,
                me,
                ml,
            ),
            rep,
            h,
        )
    }
}

#[k::function(total, internal)]
pub fn HandleEntryIsOwn(e: Term<HandleEntry>) -> Term<Bool>;

k::equations! {
    for HandleEntryIsOwn;
    heio: HandleEntryCtor::HandleEntry(_, is_own, _, _) => is_own;
}

#[k::function(total, internal)]
pub fn HandleEntryRep(e: Term<HandleEntry>) -> Term<Int>;

k::equations! {
    for HandleEntryRep;
    her: HandleEntryCtor::HandleEntry(rep, _, _, _) => rep;
}

#[k::function(total, internal)]
pub fn HandleEntryLendCount(e: Term<HandleEntry>) -> Term<Int>;

k::equations! {
    for HandleEntryLendCount;
    helc: HandleEntryCtor::HandleEntry(_, _, lc, _) => lc;
}

#[k::function(total, internal)]
pub fn HandleEntryResId(e: Term<HandleEntry>) -> Term<Int>;

k::equations! {
    for HandleEntryResId;
    herid: HandleEntryCtor::HandleEntry(_, _, _, rid) => rid;
}

#[k::function(total, internal)]
pub fn CompInstHasBorrowedHandles(ci: Term<CompInst>) -> Term<Bool>;

k::equations! {
    for CompInstHasBorrowedHandles;
    cihbh: CompInstCtor::CompInst(_, _, Pool::Slots(_, _, borrowed), _, _) => borrowed > 0;
}

#[k::function(total, internal)]
pub fn DecLendCount(lc: Term<Int>) -> Term<Int> {
    if lc > 0 { lc - 1 } else { 0 }
}

#[k::function(total, internal)]
pub fn DecHandleLend(e: Term<HandleEntry>) -> Term<HandleEntry>;

k::equations! {
    for DecHandleLend;
    dhl: HandleEntryCtor::HandleEntry(rep, is_own, lc, rid) =>
        HandleEntryCtor::HandleEntry(rep, is_own, DecLendCount(lc), rid);
}

#[k::function(total, internal)]
pub fn ReleaseLendsList(
    hs: Term<Map<Int, HandleEntry>>,
    lenders: Term<IntList>,
) -> Term<Map<Int, HandleEntry>>;

k::equations! {
    for ReleaseLendsList;
    use IntListCtor::*;

    rll_nil: (hs, Nil()) => hs;

    #[k::requires(map::in_keys(h, hs) && k::is!(HandleEntry, map::get(hs, h)))]
    rll_cons_hit: (hs, Cons(h, rest)) =>
        ReleaseLendsList(map::update(hs, h, DecHandleLend(map::get(hs, h))), rest);

    #[k::equation(owise)]
    rll_cons_miss: (hs, Cons(_, rest)) => ReleaseLendsList(hs, rest);
}

#[k::function(total, internal)]
pub fn CompInstReleaseLends(ci: Term<CompInst>, lenders: Term<IntList>) -> Term<CompInst>;

k::equations! {
    for CompInstReleaseLends;
    cirl: (CompInstCtor::CompInst(ex, hs, nh, me, ml), lenders) =>
        CompInstCtor::CompInst(ex, ReleaseLendsList(hs, lenders), nh, me, ml);
}

#[k::function(total, internal)]
pub fn ReleaseLendsInMap(
    cis: Term<Map<Int, CompInst>>,
    cid: Term<Int>,
    lenders: Term<IntList>,
) -> Term<Map<Int, CompInst>> {
    if map::in_keys(cid, cis) {
        if k::is!(CompInst, map::get(cis, cid)) {
            map::update(cis, cid, CompInstReleaseLends(map::get(cis, cid), lenders))
        } else {
            cis
        }
    } else {
        cis
    }
}

#[k::function(total, internal)]
pub fn LendStackAddHandle(ls: Term<LendStack>, cid: Term<Int>, h: Term<Int>) -> Term<LendStack>;

k::equations! {
    for LendStackAddHandle;
    use LendStackCtor::*;

    #[k::requires(ccid == cid)]
    lsah_hit: (Push(ccid, hs, tail), cid, h) => Push(ccid, IntListCtor::Cons(h, hs), tail);

    #[k::equation(owise)]
    lsah_other: (ls, _, _) => ls;
}

#[k::function(total, internal)]
pub fn CompInstRemoveHandle(ci: Term<CompInst>, h: Term<Int>) -> Term<CompInst>;

k::equations! {
    for CompInstRemoveHandle;
    #[k::requires(map::in_keys(h, hs) && k::is!(HandleEntry, map::get(hs, h)))]
    cirh: (CompInstCtor::CompInst(ex, hs, nh, me, ml), h) =>
        CompInstCtor::CompInst(ex, map::remove(hs, h), ReleaseSlot(nh, h, HandleEntryIsOwn(map::get(hs, h))), me, ml);
    #[k::equation(owise)]
    no_slot_to_release: (ci, _) => ci;
}

#[k::function(total, internal)]
pub fn CompInstHasHandle(ci: Term<CompInst>, h: Term<Int>) -> Term<Bool>;

k::equations! {
    for CompInstHasHandle;
    cihh: (CompInstCtor::CompInst(_, hs, _, _, _), h) => map::in_keys(h, hs);
}

#[k::function(total, internal)]
pub fn CompInstGetHandle(ci: Term<CompInst>, h: Term<Int>) -> Term<HandleEntry>;

k::equations! {
    for CompInstGetHandle;
    #[k::requires(map::in_keys(h, hs) && k::is!(HandleEntry, map::get(hs, h)))]
    cigh: (CompInstCtor::CompInst(_, hs, _, _, _), h) => map::get(hs, h);
    #[k::equation(owise)]
    cigh_miss: (_, _) => HandleEntryCtor::HandleEntry(0, false, 0, -1);
}

#[k::function(total, internal)]
pub fn ResInfoOwner(ri: Term<ResInfo>) -> Term<Int>;

k::equations! {
    for ResInfoOwner;
    rio: ResInfoCtor::ResInfo(owner, _) => owner;
}

#[k::function(total, internal)]
pub fn ResInfoDtor(ri: Term<ResInfo>) -> Term<Int>;

k::equations! {
    for ResInfoDtor;
    rid: ResInfoCtor::ResInfo(_, dtor) => dtor;
}

#[k::function(total, internal)]
pub fn OptsMemAddr(opts: Term<CanonOptRec>) -> Term<Int>;

k::equations! {
    for OptsMemAddr;
    oma: CanonOptRecCtor::Opts(m, _, _) => m;
}

#[k::function(total, internal)]
pub fn OptsReallocAddr(opts: Term<CanonOptRec>) -> Term<Int>;

k::equations! {
    for OptsReallocAddr;
    ora: CanonOptRecCtor::Opts(_, r, _) => r;
}

#[k::function(total, internal)]
pub fn OptsPostReturnAddr(opts: Term<CanonOptRec>) -> Term<Int>;

k::equations! {
    for OptsPostReturnAddr;
    opra: CanonOptRecCtor::Opts(_, _, pr) => pr;
}

#[k::function(total, assumed = "width is positive and v is normalized", internal)]
pub fn EncodeLEBytes(width: Term<Int>, val: Term<Int>) -> Term<Bytes> {
    if width <= 0 {
        bytes::empty()
    } else {
        bytes::from_int(
            width,
            int::rem_euclid(val, int::pow(256, width)),
            bytes::little_endian(),
        )
    }
}

#[k::function(total, internal)]
pub fn DecodeLEU(bs: Term<Bytes>) -> Term<Int> {
    bytes::to_int(bs, bytes::little_endian(), bytes::unsigned())
}

#[k::function(total, internal)]
pub fn DecodeLES(bs: Term<Bytes>) -> Term<Int> {
    bytes::to_int(bs, bytes::little_endian(), bytes::signed())
}

#[k::function(total, internal)]
pub fn ReadMemU32(m: Term<MemInst>, ptr: Term<Int>) -> Term<Int> {
    DecodeLEU(MemReadSlice(m, ptr, 4))
}

#[k::function(total, internal)]
pub fn WriteMemU32(m: Term<MemInst>, ptr: Term<Int>, v: Term<Int>) -> Term<MemInst> {
    MemWriteSlice(m, ptr, EncodeLEBytes(4, Chop32(v)))
}

// -- Short-circuit-safe total guard predicates (avoid strict `&&` on partial map/mem ops) --

#[k::function(total, internal)]
pub fn SafeCompMayLeave(cis: Term<Map<Int, CompInst>>, cid: Term<Int>) -> Term<Bool>;

k::equations! {
    for SafeCompMayLeave;
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    scml_hit: (cis, cid) => CompInstMayLeave(map::get(cis, cid));
    #[k::equation(owise)]
    scml_miss: (_, _) => false;
}

#[k::function(total, internal)]
pub fn SafeCanRepHandle(
    cis: Term<Map<Int, CompInst>>,
    cid: Term<Int>,
    h: Term<Int>,
    res_id: Term<Int>,
) -> Term<Bool> {
    if map::in_keys(cid, cis) {
        if k::is!(CompInst, map::get(cis, cid)) {
            if CompInstHasHandle(map::get(cis, cid), h) {
                HandleEntryResId(CompInstGetHandle(map::get(cis, cid), h)) == res_id
            } else {
                false
            }
        } else {
            false
        }
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn SafeCanDropHandle(
    cis: Term<Map<Int, CompInst>>,
    cid: Term<Int>,
    h: Term<Int>,
    res_id: Term<Int>,
) -> Term<Bool> {
    if map::in_keys(cid, cis) {
        if k::is!(CompInst, map::get(cis, cid)) {
            if CompInstMayLeave(map::get(cis, cid)) {
                if CompInstHasHandle(map::get(cis, cid), h) {
                    HandleEntryResId(CompInstGetHandle(map::get(cis, cid), h)) == res_id
                        && HandleEntryLendCount(CompInstGetHandle(map::get(cis, cid), h)) == 0
                } else {
                    false
                }
            } else {
                false
            }
        } else {
            false
        }
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn SafeDropNeedsDtor(
    cis: Term<Map<Int, CompInst>>,
    dtors: Term<Map<Int, ResInfo>>,
    cid: Term<Int>,
    h: Term<Int>,
    res_id: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeDropNeedsDtor;
    #[k::requires(
        SafeCanDropHandle(cis, cid, h, res_id)
        && map::in_keys(cid, cis)
        && k::is!(CompInst, map::get(cis, cid))
        && HandleEntryIsOwn(CompInstGetHandle(map::get(cis, cid), h))
        && map::in_keys(res_id, dtors)
        && k::is!(ResInfo, map::get(dtors, res_id))
    )]
    sdnd_hit: (cis, dtors, cid, h, res_id) => ResInfoDtor(map::get(dtors, res_id)) >= 0;
    #[k::equation(owise)]
    sdnd_miss: (_, _, _, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeIsResOwner(
    dtors: Term<Map<Int, ResInfo>>,
    res_id: Term<Int>,
    cid: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeIsResOwner;
    #[k::requires(map::in_keys(res_id, dtors) && k::is!(ResInfo, map::get(dtors, res_id)))]
    siro_hit: (dtors, res_id, cid) => ResInfoOwner(map::get(dtors, res_id)) == cid;
    #[k::equation(owise)]
    siro_miss: (_, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeMemFits(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
    len: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeMemFits;
    #[k::requires(map::in_keys(mem_addr, mems) && k::is!(MemInst, map::get(mems, mem_addr)))]
    smf_hit: (mems, mem_addr, ptr, len) => MemFitsRange(map::get(mems, mem_addr), ptr, len);
    #[k::equation(owise)]
    smf_miss: (_, _, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeMemValidChar(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeMemValidChar;
    #[k::requires(
        map::in_keys(mem_addr, mems)
        && k::is!(MemInst, map::get(mems, mem_addr))
        && MemFitsRange(map::get(mems, mem_addr), ptr, 4)
    )]
    smvc_hit: (mems, mem_addr, ptr) =>
        IsValidChar(DecodeLEU(MemReadSlice(map::get(mems, mem_addr), ptr, 4)));
    #[k::equation(owise)]
    smvc_miss: (_, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeMemValidFlatStr(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
    len: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeMemValidFlatStr;
    #[k::requires(
        len < MAX_STRING_BYTE_LENGTH
        && map::in_keys(mem_addr, mems)
        && k::is!(MemInst, map::get(mems, mem_addr))
        && MemFitsRange(map::get(mems, mem_addr), ptr, len)
    )]
    smvfs_hit: (mems, mem_addr, ptr, len) =>
        IsValidUtf8(MemReadSlice(map::get(mems, mem_addr), ptr, len));
    #[k::equation(owise)]
    smvfs_miss: (_, _, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeMemValidStrAt(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeMemValidStrAt;
    #[k::requires(
        map::in_keys(mem_addr, mems)
        && k::is!(MemInst, map::get(mems, mem_addr))
        && MemFitsRange(map::get(mems, mem_addr), ptr, 8)
    )]
    smvsa_hit: (mems, mem_addr, ptr) => SafeMemValidFlatStr(
        mems,
        mem_addr,
        ReadMemU32(map::get(mems, mem_addr), ptr),
        ReadMemU32(map::get(mems, mem_addr), ptr + 4),
    );
    #[k::equation(owise)]
    smvsa_miss: (_, _, _) => false;
}

#[k::function(total, underspecified = "CompTypeAlign(ety) is always >= 1", internal)]
pub fn SafeMemValidListAt(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
    ety: Term<CompTypeRec>,
) -> Term<Bool> {
    if SafeMemFits(mems, mem_addr, ptr, 8) {
        if map::in_keys(mem_addr, mems) {
            if k::is!(MemInst, map::get(mems, mem_addr)) {
                if int::rem_euclid(
                    ReadMemU32(map::get(mems, mem_addr), ptr),
                    CompTypeAlign(ety),
                ) == 0
                {
                    SafeMemFits(
                        mems,
                        mem_addr,
                        ReadMemU32(map::get(mems, mem_addr), ptr),
                        ReadMemU32(map::get(mems, mem_addr), ptr + 4) * CompTypeSize(ety),
                    )
                } else {
                    false
                }
            } else {
                false
            }
        } else {
            false
        }
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn SafeMemReadLt(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
    width: Term<Int>,
    bound: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeMemReadLt;
    #[k::requires(
        map::in_keys(mem_addr, mems)
        && k::is!(MemInst, map::get(mems, mem_addr))
        && MemFitsRange(map::get(mems, mem_addr), ptr, width)
    )]
    smrl_hit: (mems, mem_addr, ptr, width, bound) =>
        DecodeLEU(MemReadSlice(map::get(mems, mem_addr), ptr, width)) < bound;
    #[k::equation(owise)]
    smrl_miss: (_, _, _, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeMemReadByte(
    mems: Term<Map<Int, MemInst>>,
    mem_addr: Term<Int>,
    ptr: Term<Int>,
) -> Term<Int>;

k::equations! {
    for SafeMemReadByte;
    #[k::requires(
        map::in_keys(mem_addr, mems)
        && k::is!(MemInst, map::get(mems, mem_addr))
        && MemFitsRange(map::get(mems, mem_addr), ptr, 1)
    )]
    smrb_hit: (mems, mem_addr, ptr) => DecodeLEU(MemReadSlice(map::get(mems, mem_addr), ptr, 1));
    #[k::equation(owise)]
    smrb_miss: (_, _, _) => -1;
}

#[k::function(total, internal)]
pub fn SafeCompFuncCanEnter(
    cfs: Term<Map<Int, CompFuncInst>>,
    cis: Term<Map<Int, CompInst>>,
    faddr: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeCompFuncCanEnter;
    #[k::requires(
        map::in_keys(faddr, cfs)
        && k::is!(CompFuncInst, map::get(cfs, faddr))
        && CompFuncIsValid(map::get(cfs, faddr))
        && map::in_keys(CompFuncCompId(map::get(cfs, faddr)), cis)
        && k::is!(CompInst, map::get(cis, CompFuncCompId(map::get(cfs, faddr))))
    )]
    scfce_hit: (cfs, cis, faddr) => CompInstMayEnter(map::get(cis, CompFuncCompId(map::get(cfs, faddr))));
    #[k::equation(owise)]
    scfce_miss: (_, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeCanonLowerReady(
    cis: Term<Map<Int, CompInst>>,
    cfs: Term<Map<Int, CompFuncInst>>,
    caller_cid: Term<Int>,
    tfaddr: Term<Int>,
) -> Term<Bool>;

k::equations! {
    for SafeCanonLowerReady;
    #[k::requires(
        SafeCompMayLeave(cis, caller_cid)
        && map::in_keys(tfaddr, cfs)
        && k::is!(CompFuncInst, map::get(cfs, tfaddr))
    )]
    sclr_hit: (cis, cfs, caller_cid, tfaddr) => CompFuncIsValid(map::get(cfs, tfaddr));
    #[k::equation(owise)]
    sclr_miss: (_, _, _, _) => false;
}

#[k::function(total, internal)]
pub fn FlatTypeToNormValType(ft: Term<FlatType>) -> Term<NormValType>;

k::equations! {
    for FlatTypeToNormValType;
    ftnv_i32: FlatTypeCtor::FlatI32() => NormValTypeCtor::NI32();
    ftnv_i64: FlatTypeCtor::FlatI64() => NormValTypeCtor::NI64();
}

#[k::function(total, internal)]
pub fn FlatTypesToNormValTypes(fs: Term<FlatTypeList>) -> Term<NormValTypeList>;

k::equations! {
    for FlatTypesToNormValTypes;
    use FlatTypeListCtor::*;
    ftsnv_nil: Nil() => NormValTypeListCtor::Nil();
    ftsnv_cons: Cons(h, t) =>
        NormValTypeListCtor::Cons(FlatTypeToNormValType(h), FlatTypesToNormValTypes(t));
}

#[k::function(total, internal)]
pub fn CanonLowerCoreBaseParams(fps: Term<FlatTypeList>) -> Term<NormValTypeList> {
    if FlatTypeListLen(fps) <= MAX_FLAT_PARAMS {
        FlatTypesToNormValTypes(fps)
    } else {
        NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil())
    }
}

#[k::function(total, internal)]
pub fn CanonLowerCoreParamTypesOf(
    fps: Term<FlatTypeList>,
    frs: Term<FlatTypeList>,
) -> Term<NormValTypeList> {
    if FlatTypeListLen(frs) > MAX_FLAT_RESULTS {
        AppendNormValTypes(
            CanonLowerCoreBaseParams(fps),
            NormValTypeListCtor::Cons(NormValTypeCtor::NI32(), NormValTypeListCtor::Nil()),
        )
    } else {
        CanonLowerCoreBaseParams(fps)
    }
}

#[k::function(total, internal)]
pub fn CanonLowerCoreResultTypesOf(frs: Term<FlatTypeList>) -> Term<NormValTypeList> {
    if FlatTypeListLen(frs) <= MAX_FLAT_RESULTS {
        FlatTypesToNormValTypes(frs)
    } else {
        NormValTypeListCtor::Nil()
    }
}

#[k::function(total, internal)]
pub fn CanonLowerCoreFuncTypeOf(cf: Term<CompFuncInst>) -> Term<NormFuncType> {
    if CompFuncIsValid(cf) {
        NormFuncTypeCtor::FuncType(
            CanonLowerCoreParamTypesOf(
                FlattenCompTypeList(CompFuncParamTypes(cf)),
                FlattenCompTypeList(CompFuncResultTypes(cf)),
            ),
            CanonLowerCoreResultTypesOf(FlattenCompTypeList(CompFuncResultTypes(cf))),
        )
    } else {
        NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil())
    }
}

#[k::function(total, internal)]
pub fn SafeCanonLowerCoreFuncType(
    cfs: Term<Map<Int, CompFuncInst>>,
    faddr: Term<Int>,
) -> Term<NormFuncType> {
    if map::in_keys(faddr, cfs) {
        if k::is!(CompFuncInst, map::get(cfs, faddr)) {
            CanonLowerCoreFuncTypeOf(map::get(cfs, faddr))
        } else {
            NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil())
        }
    } else {
        NormFuncTypeCtor::FuncType(NormValTypeListCtor::Nil(), NormValTypeListCtor::Nil())
    }
}

// ---------------------------------------------------------------------------
// Small-step Canonical ABI Control Markers
// ---------------------------------------------------------------------------

#[k::constructors(sort = ExecControl, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CanonAbiControl {
    // -- Memory allocation via `realloc(0, 0, align, byte_len)` --
    #[k::syntax("#cabiAlloc({opts}, {align}, {size})")]
    CabiAlloc { opts: CanonOptRec, align: Int, size: Int },
    #[k::syntax("#cabiAllocDone({opts}, {align}, {size}, {saved_stack})")]
    CabiAllocDone { opts: CanonOptRec, align: Int, size: Int, saved_stack: ValStack },
    #[k::syntax("#cabiPtr({ptr})")]
    CabiPtr { ptr: Int },

    // -- Linear memory Store (`StoreCompVal` consumes itself on completion) --
    #[k::syntax("#cabiStore({comp_id}, {opts}, {ptr}, {ty}, {val})")]
    CabiStore {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        ty: CompTypeRec,
        val: CompVal,
    },
    #[k::syntax("#cabiStoreStrCont({opts}, {ptr}, {bs})")]
    CabiStoreStrCont { opts: CanonOptRec, ptr: Int, bs: Bytes },
    #[k::syntax("#cabiStoreListCont({comp_id}, {opts}, {ptr}, {elem_ty}, {elems}, {len})")]
    CabiStoreListCont {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        elem_ty: CompTypeRec,
        elems: CompValList,
        len: Int,
    },
    #[k::syntax("#cabiStoreElems({comp_id}, {opts}, {elem_ptr}, {elem_ty}, {elem_size}, {elems})")]
    CabiStoreElems {
        comp_id: Int,
        opts: CanonOptRec,
        elem_ptr: Int,
        elem_ty: CompTypeRec,
        elem_size: Int,
        elems: CompValList,
    },
    #[k::syntax("#cabiStoreRecord({comp_id}, {opts}, {off}, {field_tys}, {field_vals})")]
    CabiStoreRecord {
        comp_id: Int,
        opts: CanonOptRec,
        off: Int,
        field_tys: NamedCompTypeList,
        field_vals: CompFieldValList,
    },
    #[k::syntax("#cabiStoreTuple({comp_id}, {opts}, {off}, {elem_tys}, {elem_vals})")]
    CabiStoreTuple {
        comp_id: Int,
        opts: CanonOptRec,
        off: Int,
        elem_tys: CompTypeList,
        elem_vals: CompValList,
    },

    // -- Linear memory Load (produces `#cabiVal(v)` on `<k>`) --
    #[k::syntax("#cabiLoad({comp_id}, {opts}, {ptr}, {ty})")]
    CabiLoad {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        ty: CompTypeRec,
    },
    #[k::syntax("#cabiVal({val})")]
    CabiVal { val: CompVal },
    #[k::syntax("#cabiLoadListElems({comp_id}, {opts}, {ptr}, {elem_ty}, {elem_size}, {rem}, {acc})")]
    CabiLoadListElems {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        elem_ty: CompTypeRec,
        elem_size: Int,
        rem: Int,
        acc: CompValList,
    },
    #[k::syntax("#cabiLoadListElemDone({comp_id}, {opts}, {next_ptr}, {elem_ty}, {elem_size}, {rem}, {acc})")]
    CabiLoadListElemDone {
        comp_id: Int,
        opts: CanonOptRec,
        next_ptr: Int,
        elem_ty: CompTypeRec,
        elem_size: Int,
        rem: Int,
        acc: CompValList,
    },
    #[k::syntax("#cabiLoadRecordFields({comp_id}, {opts}, {off}, {field_tys}, {acc})")]
    CabiLoadRecordFields {
        comp_id: Int,
        opts: CanonOptRec,
        off: Int,
        field_tys: NamedCompTypeList,
        acc: CompFieldValList,
    },
    #[k::syntax("#cabiLoadRecordFieldDone({comp_id}, {opts}, {next_off}, {name}, {rest}, {acc})")]
    CabiLoadRecordFieldDone {
        comp_id: Int,
        opts: CanonOptRec,
        next_off: Int,
        name: string::String,
        rest: NamedCompTypeList,
        acc: CompFieldValList,
    },
    #[k::syntax("#cabiLoadTupleElems({comp_id}, {opts}, {off}, {elem_tys}, {acc})")]
    CabiLoadTupleElems {
        comp_id: Int,
        opts: CanonOptRec,
        off: Int,
        elem_tys: CompTypeList,
        acc: CompValList,
    },
    #[k::syntax("#cabiLoadTupleElemDone({comp_id}, {opts}, {next_off}, {rest}, {acc})")]
    CabiLoadTupleElemDone {
        comp_id: Int,
        opts: CanonOptRec,
        next_off: Int,
        rest: CompTypeList,
        acc: CompValList,
    },
    #[k::syntax("#cabiWrapVariant({case_name})")]
    CabiWrapVariant { case_name: string::String },
    #[k::syntax("#cabiWrapOptionSome")]
    CabiWrapOptionSome(),
    #[k::syntax("#cabiWrapResultOk")]
    CabiWrapResultOk(),
    #[k::syntax("#cabiWrapResultErr")]
    CabiWrapResultErr(),

    // -- Flat Lowering (produces `#cabiFlatVals(vals)` on `<k>`) --
    #[k::syntax("#cabiLowerFlat({comp_id}, {opts}, {ty}, {val})")]
    CabiLowerFlat {
        comp_id: Int,
        opts: CanonOptRec,
        ty: CompTypeRec,
        val: CompVal,
    },
    #[k::syntax("#cabiFlatVals({vals})")]
    CabiFlatVals { vals: ValList },
    #[k::syntax("#cabiLowerFlatList({comp_id}, {opts}, {tys}, {vals}, {acc})")]
    CabiLowerFlatList {
        comp_id: Int,
        opts: CanonOptRec,
        tys: CompTypeList,
        vals: CompValList,
        acc: ValList,
    },
    #[k::syntax("#cabiLowerFlatListStep({comp_id}, {opts}, {tys}, {vals}, {acc})")]
    CabiLowerFlatListStep {
        comp_id: Int,
        opts: CanonOptRec,
        tys: CompTypeList,
        vals: CompValList,
        acc: ValList,
    },
    #[k::syntax("#cabiLowerFlatRecord({comp_id}, {opts}, {field_tys}, {field_vals}, {acc})")]
    CabiLowerFlatRecord {
        comp_id: Int,
        opts: CanonOptRec,
        field_tys: NamedCompTypeList,
        field_vals: CompFieldValList,
        acc: ValList,
    },
    #[k::syntax("#cabiLowerFlatRecordStep({comp_id}, {opts}, {field_tys}, {field_vals}, {acc})")]
    CabiLowerFlatRecordStep {
        comp_id: Int,
        opts: CanonOptRec,
        field_tys: NamedCompTypeList,
        field_vals: CompFieldValList,
        acc: ValList,
    },
    #[k::syntax("#cabiLowerFlatStrCont({opts}, {bs})")]
    CabiLowerFlatStrCont { opts: CanonOptRec, bs: Bytes },
    #[k::syntax("#cabiLowerFlatListPtrCont({comp_id}, {opts}, {elem_ty}, {elems}, {len})")]
    CabiLowerFlatListPtrCont {
        comp_id: Int,
        opts: CanonOptRec,
        elem_ty: CompTypeRec,
        elems: CompValList,
        len: Int,
    },
    #[k::syntax("#cabiLowerFlatListFinish({ptr}, {len})")]
    CabiLowerFlatListFinish { ptr: Int, len: Int },
    #[k::syntax("#cabiPrefixDiscCoerce({disc}, {joined_tys})")]
    CabiPrefixDiscCoerce { disc: Int, joined_tys: FlatTypeList },

    // -- Flat Lifting (produces `#cabiVal(v)` or `#cabiCompVals(vs)` on `<k>`) --
    #[k::syntax("#cabiLiftFlat({comp_id}, {opts}, {ty}, {vals})")]
    CabiLiftFlat {
        comp_id: Int,
        opts: CanonOptRec,
        ty: CompTypeRec,
        vals: ValList,
    },
    #[k::syntax("#cabiLiftFlatList({comp_id}, {opts}, {tys}, {vals}, {acc})")]
    CabiLiftFlatList {
        comp_id: Int,
        opts: CanonOptRec,
        tys: CompTypeList,
        vals: ValList,
        acc: CompValList,
    },
    #[k::syntax("#cabiLiftFlatListStep({comp_id}, {opts}, {tys}, {vals}, {acc})")]
    CabiLiftFlatListStep {
        comp_id: Int,
        opts: CanonOptRec,
        tys: CompTypeList,
        vals: ValList,
        acc: CompValList,
    },
    #[k::syntax("#cabiLiftFlatRecord({comp_id}, {opts}, {field_tys}, {vals}, {acc})")]
    CabiLiftFlatRecord {
        comp_id: Int,
        opts: CanonOptRec,
        field_tys: NamedCompTypeList,
        vals: ValList,
        acc: CompFieldValList,
    },
    #[k::syntax("#cabiLiftFlatRecordStep({comp_id}, {opts}, {name}, {field_tys}, {vals}, {acc})")]
    CabiLiftFlatRecordStep {
        comp_id: Int,
        opts: CanonOptRec,
        name: string::String,
        field_tys: NamedCompTypeList,
        vals: ValList,
        acc: CompFieldValList,
    },
    #[k::syntax("#cabiCompVals({vals})")]
    CabiCompVals { vals: CompValList },

    // -- Top-level component function call (`canon lift`) --
    #[k::syntax("#callCompFunc({func_addr}, {args})")]
    CallCompFunc { func_addr: Int, args: CompValList },
    #[k::syntax("#cabiLiftCallCore({comp_id}, {core_func}, {result_tys}, {opts})")]
    CabiLiftCallCore {
        comp_id: Int,
        core_func: Int,
        result_tys: CompTypeList,
        opts: CanonOptRec,
    },
    #[k::syntax("#cabiLiftStoreParamsDone({comp_id}, {core_func}, {result_tys}, {opts}, {ptr})")]
    CabiLiftStoreParamsDone {
        comp_id: Int,
        core_func: Int,
        result_tys: CompTypeList,
        opts: CanonOptRec,
        ptr: Int,
    },
    #[k::syntax("#cabiLiftStoreParamsCont({comp_id}, {core_func}, {param_tys}, {args}, {result_tys}, {opts})")]
    CabiLiftStoreParamsCont {
        comp_id: Int,
        core_func: Int,
        param_tys: CompTypeList,
        args: CompValList,
        result_tys: CompTypeList,
        opts: CanonOptRec,
    },
    #[k::syntax("#cabiLiftAfterCore({comp_id}, {result_tys}, {opts}, {saved_stack})")]
    CabiLiftAfterCore {
        comp_id: Int,
        result_tys: CompTypeList,
        opts: CanonOptRec,
        saved_stack: ValStack,
    },
    #[k::syntax("#cabiLiftPostReturn({comp_id}, {opts}, {raw_results})")]
    CabiLiftPostReturn {
        comp_id: Int,
        opts: CanonOptRec,
        raw_results: ValList,
    },
    #[k::syntax("#cabiLiftFinish({comp_id}, {lifted_results}, {saved_stack})")]
    CabiLiftFinish {
        comp_id: Int,
        lifted_results: CompValList,
        saved_stack: ValStack,
    },
    #[k::syntax("#cabiUnpackTupleToCompVals")]
    CabiUnpackTupleToCompVals(),

    // -- `canon lower` call from Core Wasm --
    #[k::syntax("#cabiLowerDispatch({caller_comp}, {target_func}, {opts}, {param_tys}, {result_tys}, {saved_stack})")]
    CabiLowerDispatch {
        caller_comp: Int,
        target_func: Int,
        opts: CanonOptRec,
        param_tys: CompTypeList,
        result_tys: CompTypeList,
        saved_stack: ValStack,
    },
    #[k::syntax("#cabiLowerInvokeTarget({caller_comp}, {target_func}, {opts}, {result_tys}, {retptr}, {saved_stack})")]
    CabiLowerInvokeTarget {
        caller_comp: Int,
        target_func: Int,
        opts: CanonOptRec,
        result_tys: CompTypeList,
        retptr: Int,
        saved_stack: ValStack,
    },
    #[k::syntax("#cabiLowerAfterTarget({caller_comp}, {opts}, {result_tys}, {retptr}, {saved_stack})")]
    CabiLowerAfterTarget {
        caller_comp: Int,
        opts: CanonOptRec,
        result_tys: CompTypeList,
        retptr: Int,
        saved_stack: ValStack,
    },
    #[k::syntax("#cabiLowerPushFlatResults({caller_comp}, {saved_stack})")]
    CabiLowerPushFlatResults { caller_comp: Int, saved_stack: ValStack },
    #[k::syntax("#cabiLowerStoreResultsDone({caller_comp}, {saved_stack})")]
    CabiLowerStoreResultsDone { caller_comp: Int, saved_stack: ValStack },
}

// ---------------------------------------------------------------------------
// Execution Rules for Canonical ABI + Resource Intrinsics
// ---------------------------------------------------------------------------

k::rules! {
    for WasmMachine;
    use CanonAbiAuxControl::*;
    use CanonAbiControl::*;
    use CompTypeRecCtor::*;
    use CompValCtor::*;
    use CoreCallControl::*;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;
    use ValCtor::*;

    // =======================================================================
    // 1. Resource Canonical Intrinsics (`canon resource.{new,drop,rep}`)
    // =======================================================================

    #[k::requires(SafeCompMayLeave(cis, cid))]
    canon_resource_new_ok: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceNew(cid, res_id)), ..],
        valstack: [ValI32(rep), rest @ ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(HandleAllocIdx(AllocHandle(map::get(cis, cid), rep, true, res_id))), ..rest],
        compinsts: map::update(cis, cid, HandleAllocInst(AllocHandle(map::get(cis, cid), rep, true, res_id))),
        status: Running(),
    };

    #[k::rule(owise)]
    canon_resource_new_trap: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceNew(_, _)), ..],
        status: Running(),
    } => {
        k: [Trap("cannot leave component instance"), ..],
        status: Running(),
    };

    #[k::requires(SafeCanRepHandle(cis, cid, h, res_id))]
    canon_resource_rep_ok: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceRep(cid, res_id)), ..],
        valstack: [ValI32(h), rest @ ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [..],
        valstack: [ValI32(HandleEntryRep(CompInstGetHandle(map::get(cis, cid), h))), ..rest],
        compinsts: cis,
        status: Running(),
    };

    #[k::rule(owise)]
    canon_resource_rep_trap: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceRep(_, _)), ..],
        status: Running(),
    } => {
        k: [Trap("unknown resource handle"), ..],
        status: Running(),
    };

    // `canon resource.drop`: own handle with destructor
    #[k::rule(priority = 45)]
    #[k::requires(SafeDropNeedsDtor(cis, dtors, cid, h, res_id))]
    canon_resource_drop_with_dtor: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceDrop(cid, res_id)), ..],
        valstack: [ValI32(h), rest @ ..],
        compinsts: cis,
        compresdtors: dtors,
        status: Running(),
    } => {
        k: [CallCoreAddr(ResInfoDtor(map::get(dtors, res_id))), ..],
        valstack: [ValI32(HandleEntryRep(CompInstGetHandle(map::get(cis, cid), h))), ..rest],
        compinsts: map::update(cis, cid, CompInstRemoveHandle(map::get(cis, cid), h)),
        compresdtors: dtors,
        status: Running(),
    };

    // `canon resource.drop`: borrowed handle OR own handle without destructor
    #[k::requires(SafeCanDropHandle(cis, cid, h, res_id))]
    canon_resource_drop_no_dtor: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceDrop(cid, res_id)), ..],
        valstack: [ValI32(h), rest @ ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [..],
        valstack: rest,
        compinsts: map::update(cis, cid, CompInstRemoveHandle(map::get(cis, cid), h)),
        status: Running(),
    };

    #[k::rule(owise)]
    canon_resource_drop_trap: {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceDrop(_, _)), ..],
        status: Running(),
    } => {
        k: [Trap("cannot drop resource handle"), ..],
        status: Running(),
    };

    // Tail-call forwarding for canonical core functions
    enter_tail_canon_lower: {
        k: [EnterTailWasmFunc(FuncInstCtor::CanonLowerFunc(cid, tf, opts, ft), args), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [EnterCoreFunc(FuncInstCtor::CanonLowerFunc(cid, tf, opts, ft)), ..],
        valstack: PushValList(args, s),
        status: Running(),
    };

    enter_tail_canon_res_new: {
        k: [EnterTailWasmFunc(FuncInstCtor::CanonResourceNew(cid, rid), args), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceNew(cid, rid)), ..],
        valstack: PushValList(args, s),
        status: Running(),
    };

    enter_tail_canon_res_drop: {
        k: [EnterTailWasmFunc(FuncInstCtor::CanonResourceDrop(cid, rid), args), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceDrop(cid, rid)), ..],
        valstack: PushValList(args, s),
        status: Running(),
    };

    enter_tail_canon_res_rep: {
        k: [EnterTailWasmFunc(FuncInstCtor::CanonResourceRep(cid, rid), args), ..],
        valstack: s,
        status: Running(),
    } => {
        k: [EnterCoreFunc(FuncInstCtor::CanonResourceRep(cid, rid)), ..],
        valstack: PushValList(args, s),
        status: Running(),
    };

    // =======================================================================
    // 2. Linear Memory Allocation via `cabi_realloc(0, 0, align, size)`
    // =======================================================================

    #[k::requires(OptsReallocAddr(opts) >= 0)]
    cabi_alloc_start: {
        k: [CabiAlloc(opts, align, size), ..],
        valstack: saved_stack,
        status: Running(),
    } => {
        k: [
            CallCoreAddr(OptsReallocAddr(opts)),
            CabiAllocDone(opts, align, size, saved_stack),
            ..
        ],
        valstack: PushValList(
            ValListCtor::Cons(
                ValI32(0),
                ValListCtor::Cons(
                    ValI32(0),
                    ValListCtor::Cons(ValI32(Chop32(align)), ValListCtor::Cons(ValI32(Chop32(size)), ValListCtor::Nil())),
                ),
            ),
            ValStackCtor::Empty(),
        ),
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_alloc_no_realloc: {
        k: [CabiAlloc(_, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("missing realloc canonical option"), ..],
        status: Running(),
    };

    #[k::requires(
        align >= 1 && int::rem_euclid(ptr, align) == 0
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, size)
    )]
    cabi_alloc_done_ok: {
        k: [CabiAllocDone(opts, align, size, saved_stack), ..],
        valstack: [ValI32(ptr), _rest @ ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiPtr(ptr), ..],
        valstack: saved_stack,
        mems: mems,
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_alloc_done_trap: {
        k: [CabiAllocDone(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("realloc returned misaligned or out-of-bounds pointer"), ..],
        status: Running(),
    };

    // =======================================================================
    // 3. Linear Memory Store (`CabiStore`)
    // =======================================================================

    // Primitives: bool, s8, u8, s16, u16, s32, u32, s64, u64, char
    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_bool: {
        k: [CabiStore(_, opts, ptr, CTBool(), CVBool(b)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, crate::semantics::BoolToI32(b)))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_s8: {
        k: [CabiStore(_, opts, ptr, CTS8(), CVS8(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_u8: {
        k: [CabiStore(_, opts, ptr, CTU8(), CVU8(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 2)
    )]
    cabi_store_s16: {
        k: [CabiStore(_, opts, ptr, CTS16(), CVS16(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(2, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 2)
    )]
    cabi_store_u16: {
        k: [CabiStore(_, opts, ptr, CTU16(), CVU16(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(2, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_store_s32: {
        k: [CabiStore(_, opts, ptr, CTS32(), CVS32(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(4, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_store_u32: {
        k: [CabiStore(_, opts, ptr, CTU32(), CVU32(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(4, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 8)
    )]
    cabi_store_s64: {
        k: [CabiStore(_, opts, ptr, CTS64(), CVS64(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(8, v))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 8)
    )]
    cabi_store_u64: {
        k: [CabiStore(_, opts, ptr, CTU64(), CVU64(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(8, v))),
        status: Running(),
    };

    #[k::requires(
        IsValidChar(cp)
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_store_char: {
        k: [CabiStore(_, opts, ptr, CTChar(), CVChar(cp)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(4, cp))),
        status: Running(),
    };

    // String (UTF-8): allocate buffer, copy bytes, write (str_ptr, byte_len) at ptr
    cabi_store_string: {
        k: [CabiStore(_, opts, ptr, CTString(), CVString(bs)), ..],
        status: Running(),
    } => {
        k: [
            CabiAlloc(opts, 1, bytes::length(bs)),
            CabiStoreStrCont(opts, ptr, bs),
            ..
        ],
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 8)
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), str_ptr, bytes::length(bs))
    )]
    cabi_store_string_cont: {
        k: [CabiPtr(str_ptr), CabiStoreStrCont(opts, ptr, bs), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            WriteMemU32(
                WriteMemU32(
                    MemWriteSlice(map::get(mems, OptsMemAddr(opts)), str_ptr, bs),
                    ptr,
                    str_ptr,
                ),
                ptr + 4,
                bytes::length(bs),
            ),
        ),
        status: Running(),
    };

    // List: allocate len * elem_size, store each element, write (elem_ptr, len) at ptr
    cabi_store_list: {
        k: [CabiStore(cid, opts, ptr, CTList(elem_ty), CVList(elems)), ..],
        status: Running(),
    } => {
        k: [
            CabiAlloc(opts, CompTypeAlign(elem_ty), CompValListLen(elems) * CompTypeSize(elem_ty)),
            CabiStoreListCont(cid, opts, ptr, elem_ty, elems, CompValListLen(elems)),
            ..
        ],
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 8)
    )]
    cabi_store_list_cont: {
        k: [CabiPtr(elem_ptr), CabiStoreListCont(cid, opts, ptr, elem_ty, elems, len), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiStoreElems(cid, opts, elem_ptr, elem_ty, CompTypeSize(elem_ty), elems), ..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            WriteMemU32(WriteMemU32(map::get(mems, OptsMemAddr(opts)), ptr, elem_ptr), ptr + 4, len),
        ),
        status: Running(),
    };

    cabi_store_elems_done: {
        k: [CabiStoreElems(_, _, _, _, _, CompValListCtor::Nil()), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    cabi_store_elems_step: {
        k: [CabiStoreElems(cid, opts, eptr, ety, esz, CompValListCtor::Cons(v, rest)), ..],
        status: Running(),
    } => {
        k: [
            CabiStore(cid, opts, eptr, ety, v),
            CabiStoreElems(cid, opts, eptr + esz, ety, esz, rest),
            ..
        ],
        status: Running(),
    };

    // Record
    cabi_store_record: {
        k: [CabiStore(cid, opts, ptr, CTRecord(ftys), CVRecord(fvals)), ..],
        status: Running(),
    } => {
        k: [CabiStoreRecord(cid, opts, ptr, ftys, fvals), ..],
        status: Running(),
    };

    cabi_store_record_done: {
        k: [CabiStoreRecord(_, _, _, NamedCompTypeListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    cabi_store_record_step: {
        k: [CabiStoreRecord(cid, opts, off, NamedCompTypeListCtor::Cons(NamedCompTypeCtor::Entry(n, ty), rest), fvals), ..],
        status: Running(),
    } => {
        k: [
            CabiStore(cid, opts, AlignTo(off, CompTypeAlign(ty)), ty, LookupRecordFieldVal(fvals, n)),
            CabiStoreRecord(cid, opts, AlignTo(off, CompTypeAlign(ty)) + CompTypeSize(ty), rest, fvals),
            ..
        ],
        status: Running(),
    };

    // The entire tuple must fit, including padding and inactive variant payloads.
    // Check before the first store to avoid a partial write on bounds failure.
    #[k::requires(SafeMemFits(mems, OptsMemAddr(opts), ptr, CompTypeSize(CTTuple(etys))))]
    cabi_store_tuple: {
        k: [CabiStore(cid, opts, ptr, CTTuple(etys), CVTuple(evals)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiStoreTuple(cid, opts, ptr, etys, evals), ..],
        mems: mems,
        status: Running(),
    };

    cabi_store_tuple_done: {
        k: [CabiStoreTuple(_, _, _, CompTypeListCtor::Nil(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    cabi_store_tuple_step: {
        k: [CabiStoreTuple(cid, opts, off, CompTypeListCtor::Cons(ty, rtys), CompValListCtor::Cons(v, rvals)), ..],
        status: Running(),
    } => {
        k: [
            CabiStore(cid, opts, AlignTo(off, CompTypeAlign(ty)), ty, v),
            CabiStoreTuple(cid, opts, AlignTo(off, CompTypeAlign(ty)) + CompTypeSize(ty), rtys, rvals),
            ..
        ],
        status: Running(),
    };

    // Variant
    #[k::requires(
        VariantCaseIndex(cases, cname, 0) >= 0
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, DiscriminantByteSize(NamedOptCompTypeListLen(cases)))
    )]
    cabi_store_variant_unit: {
        k: [CabiStore(_, opts, ptr, CTVariant(cases), CVVariant(cname, OptCompValCtor::OptNone())), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            MemWriteSlice(
                map::get(mems, OptsMemAddr(opts)),
                ptr,
                EncodeLEBytes(DiscriminantByteSize(NamedOptCompTypeListLen(cases)), VariantCaseIndex(cases, cname, 0)),
            ),
        ),
        status: Running(),
    };

    #[k::requires(
        VariantCaseIndex(cases, cname, 0) >= 0
        && k::is!(OptCompTypeRec, VariantCaseTypeAt(cases, VariantCaseIndex(cases, cname, 0)))
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, DiscriminantByteSize(NamedOptCompTypeListLen(cases)))
    )]
    cabi_store_variant_payload: {
        k: [CabiStore(cid, opts, ptr, CTVariant(cases), CVVariant(cname, OptCompValCtor::OptSome(pv))), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiStoreOptPayload(
                cid,
                opts,
                AlignTo(ptr + DiscriminantByteSize(NamedOptCompTypeListLen(cases)), NamedOptCompTypeListMaxAlign(cases, 1)),
                VariantCaseTypeAt(cases, VariantCaseIndex(cases, cname, 0)),
                pv,
            ),
            ..
        ],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            MemWriteSlice(
                map::get(mems, OptsMemAddr(opts)),
                ptr,
                EncodeLEBytes(DiscriminantByteSize(NamedOptCompTypeListLen(cases)), VariantCaseIndex(cases, cname, 0)),
            ),
        ),
        status: Running(),
    };

    // Enum
    #[k::requires(
        StrListIndexOf(names, cname, 0) >= 0
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, DiscriminantByteSize(StrListLen(names)))
    )]
    cabi_store_enum: {
        k: [CabiStore(_, opts, ptr, CTEnum(names), CVEnum(cname)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            MemWriteSlice(
                map::get(mems, OptsMemAddr(opts)),
                ptr,
                EncodeLEBytes(DiscriminantByteSize(StrListLen(names)), StrListIndexOf(names, cname, 0)),
            ),
        ),
        status: Running(),
    };

    // Flags
    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, FlagsByteSize(StrListLen(all_names)))
    )]
    cabi_store_flags: {
        k: [CabiStore(_, opts, ptr, CTFlags(all_names), CVFlags(set_names)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            MemWriteSlice(
                map::get(mems, OptsMemAddr(opts)),
                ptr,
                EncodeLEBytes(FlagsByteSize(StrListLen(all_names)), PackFlagsBits(all_names, set_names, 0, 0)),
            ),
        ),
        status: Running(),
    };

    // Option
    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_option_none: {
        k: [CabiStore(_, opts, ptr, CTOption(_), CVOptionNone()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, 0))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_option_some: {
        k: [CabiStore(cid, opts, ptr, CTOption(inner), CVOptionSome(v)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiStore(cid, opts, AlignTo(ptr + 1, CompTypeAlign(inner)), inner, v), ..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, 1))),
        status: Running(),
    };

    // Result
    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_result_ok_none: {
        k: [CabiStore(_, opts, ptr, CTResult(_, _), CVResultOk(OptCompValCtor::OptNone())), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, 0))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_result_ok_some: {
        k: [CabiStore(cid, opts, ptr, CTResult(ok, err), CVResultOk(OptCompValCtor::OptSome(v))), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiStoreOptPayload(cid, opts, AlignTo(ptr + 1, int::max(OptCompTypeAlign(ok), OptCompTypeAlign(err))), ok, v), ..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, 0))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_result_err_none: {
        k: [CabiStore(_, opts, ptr, CTResult(_, _), CVResultErr(OptCompValCtor::OptNone())), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, 1))),
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_store_result_err_some: {
        k: [CabiStore(cid, opts, ptr, CTResult(ok, err), CVResultErr(OptCompValCtor::OptSome(v))), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiStoreOptPayload(cid, opts, AlignTo(ptr + 1, int::max(OptCompTypeAlign(ok), OptCompTypeAlign(err))), err, v), ..],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, EncodeLEBytes(1, 1))),
        status: Running(),
    };

    // Resources: `own` & `borrow` in memory
    #[k::requires(
        map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid))
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_store_own: {
        k: [CabiStore(cid, opts, ptr, CTOwn(res_id), CVOwn(rep)), ..],
        mems: mems,
        compinsts: cis,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            WriteMemU32(map::get(mems, OptsMemAddr(opts)), ptr, HandleAllocIdx(AllocHandle(map::get(cis, cid), rep, true, res_id))),
        ),
        compinsts: map::update(cis, cid, HandleAllocInst(AllocHandle(map::get(cis, cid), rep, true, res_id))),
        status: Running(),
    };

    // `borrow` when target component defines the resource: pass raw `rep` directly (definitions.py)
    #[k::rule(priority = 45)]
    #[k::requires(SafeIsResOwner(dtors, res_id, cid) && SafeMemFits(mems, OptsMemAddr(opts), ptr, 4))]
    cabi_store_borrow_owner: {
        k: [CabiStore(cid, opts, ptr, CTBorrow(res_id), CVBorrow(rep)), ..],
        mems: mems,
        compresdtors: dtors,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(mems, OptsMemAddr(opts), WriteMemU32(map::get(mems, OptsMemAddr(opts)), ptr, rep)),
        compresdtors: dtors,
        status: Running(),
    };

    // `borrow` when target component does NOT define the resource: allocate borrowed handle
    #[k::requires(
        map::in_keys(cid, cis) && !SafeIsResOwner(dtors, res_id, cid)
        && SafeMemFits(mems, OptsMemAddr(opts), ptr, 4)
    )]
    cabi_store_borrow_foreign: {
        k: [CabiStore(cid, opts, ptr, CTBorrow(res_id), CVBorrow(rep)), ..],
        mems: mems,
        compinsts: cis,
        compresdtors: dtors,
        status: Running(),
    } => {
        k: [..],
        mems: map::update(
            mems,
            OptsMemAddr(opts),
            WriteMemU32(map::get(mems, OptsMemAddr(opts)), ptr, HandleAllocIdx(AllocHandle(map::get(cis, cid), rep, false, res_id))),
        ),
        compinsts: map::update(cis, cid, HandleAllocInst(AllocHandle(map::get(cis, cid), rep, false, res_id))),
        compresdtors: dtors,
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_store_trap: {
        k: [CabiStore(_, _, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("canonical ABI store failed"), ..],
        status: Running(),
    };

    // =======================================================================
    // 4. Linear Memory Load (`CabiLoad` -> `CabiVal(v)`)
    // =======================================================================

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_load_bool: {
        k: [CabiLoad(_, opts, ptr, CTBool()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVBool(DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 1)) != 0)), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_load_s8: {
        k: [CabiLoad(_, opts, ptr, CTS8()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVS8(DecodeLES(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 1)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 1)
    )]
    cabi_load_u8: {
        k: [CabiLoad(_, opts, ptr, CTU8()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVU8(DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 1)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 2)
    )]
    cabi_load_s16: {
        k: [CabiLoad(_, opts, ptr, CTS16()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVS16(DecodeLES(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 2)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 2)
    )]
    cabi_load_u16: {
        k: [CabiLoad(_, opts, ptr, CTU16()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVU16(DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 2)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_load_s32: {
        k: [CabiLoad(_, opts, ptr, CTS32()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVS32(DecodeLES(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 4)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_load_u32: {
        k: [CabiLoad(_, opts, ptr, CTU32()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVU32(DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 4)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 8)
    )]
    cabi_load_s64: {
        k: [CabiLoad(_, opts, ptr, CTS64()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVS64(DecodeLES(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 8)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 8)
    )]
    cabi_load_u64: {
        k: [CabiLoad(_, opts, ptr, CTU64()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVU64(DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 8)))), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(SafeMemValidChar(mems, OptsMemAddr(opts), ptr))]
    cabi_load_char: {
        k: [CabiLoad(_, opts, ptr, CTChar()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVChar(DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, 4)))), ..],
        mems: mems,
        status: Running(),
    };

    // String (UTF-8)
    #[k::requires(SafeMemValidStrAt(mems, OptsMemAddr(opts), ptr))]
    cabi_load_string: {
        k: [CabiLoad(_, opts, ptr, CTString()), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiVal(CVString(MemReadSlice(
                map::get(mems, OptsMemAddr(opts)),
                ReadMemU32(map::get(mems, OptsMemAddr(opts)), ptr),
                ReadMemU32(map::get(mems, OptsMemAddr(opts)), ptr + 4),
            ))),
            ..
        ],
        mems: mems,
        status: Running(),
    };

    // List
    #[k::requires(SafeMemValidListAt(mems, OptsMemAddr(opts), ptr, ety))]
    cabi_load_list: {
        k: [CabiLoad(cid, opts, ptr, CTList(ety)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiLoadListElems(
                cid,
                opts,
                ReadMemU32(map::get(mems, OptsMemAddr(opts)), ptr),
                ety,
                CompTypeSize(ety),
                ReadMemU32(map::get(mems, OptsMemAddr(opts)), ptr + 4),
                CompValListCtor::Nil(),
            ),
            ..
        ],
        mems: mems,
        status: Running(),
    };

    #[k::requires(rem <= 0)]
    cabi_load_list_elems_done: {
        k: [CabiLoadListElems(_, _, _, _, _, rem, acc), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVList(acc)), ..],
        status: Running(),
    };

    #[k::requires(rem > 0)]
    cabi_load_list_elems_step: {
        k: [CabiLoadListElems(cid, opts, eptr, ety, esz, rem, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLoad(cid, opts, eptr, ety),
            CabiLoadListElemDone(cid, opts, eptr + esz, ety, esz, rem - 1, acc),
            ..
        ],
        status: Running(),
    };

    cabi_load_list_elem_done: {
        k: [CabiVal(v), CabiLoadListElemDone(cid, opts, next_ptr, ety, esz, rem, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLoadListElems(cid, opts, next_ptr, ety, esz, rem, AppendCompValList(acc, CompValListCtor::Cons(v, CompValListCtor::Nil()))),
            ..
        ],
        status: Running(),
    };

    // Record
    cabi_load_record: {
        k: [CabiLoad(cid, opts, ptr, CTRecord(ftys)), ..],
        status: Running(),
    } => {
        k: [CabiLoadRecordFields(cid, opts, ptr, ftys, CompFieldValListCtor::Nil()), ..],
        status: Running(),
    };

    cabi_load_record_done: {
        k: [CabiLoadRecordFields(_, _, _, NamedCompTypeListCtor::Nil(), acc), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVRecord(acc)), ..],
        status: Running(),
    };

    cabi_load_record_step: {
        k: [CabiLoadRecordFields(cid, opts, off, NamedCompTypeListCtor::Cons(NamedCompTypeCtor::Entry(n, ty), rest), acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLoad(cid, opts, AlignTo(off, CompTypeAlign(ty)), ty),
            CabiLoadRecordFieldDone(cid, opts, AlignTo(off, CompTypeAlign(ty)) + CompTypeSize(ty), n, rest, acc),
            ..
        ],
        status: Running(),
    };

    cabi_load_record_field_done: {
        k: [CabiVal(v), CabiLoadRecordFieldDone(cid, opts, next_off, n, rest, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLoadRecordFields(
                cid,
                opts,
                next_off,
                rest,
                AppendCompFieldValList(acc, CompFieldValListCtor::Cons(CompFieldValCtor::Field(n, v), CompFieldValListCtor::Nil())),
            ),
            ..
        ],
        status: Running(),
    };

    // Indirect arguments and results reserve the full canonical tuple.
    #[k::requires(SafeMemFits(mems, OptsMemAddr(opts), ptr, CompTypeSize(CTTuple(etys))))]
    cabi_load_tuple: {
        k: [CabiLoad(cid, opts, ptr, CTTuple(etys)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiLoadTupleElems(cid, opts, ptr, etys, CompValListCtor::Nil()), ..],
        mems: mems,
        status: Running(),
    };

    cabi_load_tuple_done: {
        k: [CabiLoadTupleElems(_, _, _, CompTypeListCtor::Nil(), acc), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVTuple(acc)), ..],
        status: Running(),
    };

    cabi_load_tuple_step: {
        k: [CabiLoadTupleElems(cid, opts, off, CompTypeListCtor::Cons(ty, rest), acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLoad(cid, opts, AlignTo(off, CompTypeAlign(ty)), ty),
            CabiLoadTupleElemDone(cid, opts, AlignTo(off, CompTypeAlign(ty)) + CompTypeSize(ty), rest, acc),
            ..
        ],
        status: Running(),
    };

    cabi_load_tuple_elem_done: {
        k: [CabiVal(v), CabiLoadTupleElemDone(cid, opts, next_off, rest, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLoadTupleElems(cid, opts, next_off, rest, AppendCompValList(acc, CompValListCtor::Cons(v, CompValListCtor::Nil()))),
            ..
        ],
        status: Running(),
    };

    // Variant
    #[k::requires(SafeMemReadLt(mems, OptsMemAddr(opts), ptr, DiscriminantByteSize(NamedOptCompTypeListLen(cases)), NamedOptCompTypeListLen(cases)))]
    cabi_load_variant: {
        k: [CabiLoad(cid, opts, ptr, CTVariant(cases)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiLoadVariantCase(
                cid,
                opts,
                AlignTo(ptr + DiscriminantByteSize(NamedOptCompTypeListLen(cases)), NamedOptCompTypeListMaxAlign(cases, 1)),
                VariantCaseNameAt(cases, DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, DiscriminantByteSize(NamedOptCompTypeListLen(cases))))),
                VariantCaseTypeAt(cases, DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, DiscriminantByteSize(NamedOptCompTypeListLen(cases))))),
            ),
            ..
        ],
        mems: mems,
        status: Running(),
    };

    cabi_wrap_variant: {
        k: [CabiVal(v), CabiWrapVariant(cname), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVVariant(cname, OptCompValCtor::OptSome(v))), ..],
        status: Running(),
    };

    // Enum
    #[k::requires(SafeMemReadLt(mems, OptsMemAddr(opts), ptr, DiscriminantByteSize(StrListLen(names)), StrListLen(names)))]
    cabi_load_enum: {
        k: [CabiLoad(_, opts, ptr, CTEnum(names)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiVal(CVEnum(StrListGet(
                names,
                DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, DiscriminantByteSize(StrListLen(names)))),
            ))),
            ..
        ],
        mems: mems,
        status: Running(),
    };

    // Flags
    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, FlagsByteSize(StrListLen(names)))
    )]
    cabi_load_flags: {
        k: [CabiLoad(_, opts, ptr, CTFlags(names)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiVal(CVFlags(UnpackFlagsBits(
                names,
                DecodeLEU(MemReadSlice(map::get(mems, OptsMemAddr(opts)), ptr, FlagsByteSize(StrListLen(names)))),
                0,
            ))),
            ..
        ],
        mems: mems,
        status: Running(),
    };

    // Option
    #[k::requires(SafeMemReadByte(mems, OptsMemAddr(opts), ptr) == 0)]
    cabi_load_option_none: {
        k: [CabiLoad(_, opts, ptr, CTOption(_)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVOptionNone()), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(SafeMemReadByte(mems, OptsMemAddr(opts), ptr) == 1)]
    cabi_load_option_some: {
        k: [CabiLoad(cid, opts, ptr, CTOption(inner)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiLoad(cid, opts, AlignTo(ptr + 1, CompTypeAlign(inner)), inner), CabiWrapOptionSome(), ..],
        mems: mems,
        status: Running(),
    };

    cabi_wrap_option_some: {
        k: [CabiVal(v), CabiWrapOptionSome(), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVOptionSome(v)), ..],
        status: Running(),
    };

    // Result
    #[k::requires(SafeMemReadByte(mems, OptsMemAddr(opts), ptr) == 0)]
    cabi_load_result_ok: {
        k: [CabiLoad(cid, opts, ptr, CTResult(ok, err)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiLoadResultPayload(cid, opts, AlignTo(ptr + 1, int::max(OptCompTypeAlign(ok), OptCompTypeAlign(err))), true, ok), ..],
        mems: mems,
        status: Running(),
    };

    #[k::requires(SafeMemReadByte(mems, OptsMemAddr(opts), ptr) == 1)]
    cabi_load_result_err: {
        k: [CabiLoad(cid, opts, ptr, CTResult(ok, err)), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiLoadResultPayload(cid, opts, AlignTo(ptr + 1, int::max(OptCompTypeAlign(ok), OptCompTypeAlign(err))), false, err), ..],
        mems: mems,
        status: Running(),
    };

    cabi_wrap_result_ok: {
        k: [CabiVal(v), CabiWrapResultOk(), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVResultOk(OptCompValCtor::OptSome(v))), ..],
        status: Running(),
    };

    cabi_wrap_result_err: {
        k: [CabiVal(v), CabiWrapResultErr(), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVResultErr(OptCompValCtor::OptSome(v))), ..],
        status: Running(),
    };

    // Resources: `own` & `borrow` from memory
    #[k::requires(
        map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid))
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_load_own: {
        k: [CabiLoad(cid, opts, ptr, CTOwn(res_id)), ..],
        mems: mems,
        compinsts: cis,
        status: Running(),
    } => {
        k: [CabiFinishHandleLift(cid, true, LiftOwnHandle(map::get(cis, cid), ReadMemU32(map::get(mems, OptsMemAddr(opts)), ptr), res_id)), ..],
        mems: mems,
        compinsts: cis,
        status: Running(),
    };

    #[k::requires(
        map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid))
        && map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, 4)
    )]
    cabi_load_borrow: {
        k: [CabiLoad(cid, opts, ptr, CTBorrow(res_id)), ..],
        mems: mems,
        compinsts: cis,
        status: Running(),
    } => {
        k: [CabiFinishHandleLift(cid, false, LiftBorrowHandle(map::get(cis, cid), ReadMemU32(map::get(mems, OptsMemAddr(opts)), ptr), res_id)), ..],
        mems: mems,
        compinsts: cis,
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_load_trap: {
        k: [CabiLoad(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("canonical ABI load failed"), ..],
        status: Running(),
    };

    // =======================================================================
    // 5. Flat Lowering (`CabiLowerFlat` -> `CabiFlatVals(vals)`)
    // =======================================================================

    cabi_lf_bool: {
        k: [CabiLowerFlat(_, _, CTBool(), CVBool(b)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(crate::semantics::BoolToI32(b)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_s8: {
        k: [CabiLowerFlat(_, _, CTS8(), CVS8(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(Chop32(v)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_u8: {
        k: [CabiLowerFlat(_, _, CTU8(), CVU8(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(int::rem_euclid(v, 256)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_s16: {
        k: [CabiLowerFlat(_, _, CTS16(), CVS16(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(Chop32(v)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_u16: {
        k: [CabiLowerFlat(_, _, CTU16(), CVU16(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(int::rem_euclid(v, 65536)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_s32: {
        k: [CabiLowerFlat(_, _, CTS32(), CVS32(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(Chop32(v)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_u32: {
        k: [CabiLowerFlat(_, _, CTU32(), CVU32(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(Chop32(v)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_s64: {
        k: [CabiLowerFlat(_, _, CTS64(), CVS64(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI64(Chop64(v)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_u64: {
        k: [CabiLowerFlat(_, _, CTU64(), CVU64(v)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI64(Chop64(v)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    #[k::requires(IsValidChar(cp))]
    cabi_lf_char: {
        k: [CabiLowerFlat(_, _, CTChar(), CVChar(cp)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(cp), ValListCtor::Nil())), ..],
        status: Running(),
    };

    // Flat String (UTF-8) -> [ValI32(ptr), ValI32(len)]
    cabi_lf_string: {
        k: [CabiLowerFlat(_, opts, CTString(), CVString(bs)), ..],
        status: Running(),
    } => {
        k: [
            CabiAlloc(opts, 1, bytes::length(bs)),
            CabiLowerFlatStrCont(opts, bs),
            ..
        ],
        status: Running(),
    };

    #[k::requires(
        map::in_keys(OptsMemAddr(opts), mems) && k::is!(MemInst, map::get(mems, OptsMemAddr(opts)))
        && MemFitsRange(map::get(mems, OptsMemAddr(opts)), ptr, bytes::length(bs))
    )]
    cabi_lf_string_cont: {
        k: [CabiPtr(ptr), CabiLowerFlatStrCont(opts, bs), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(ValI32(ptr), ValListCtor::Cons(ValI32(bytes::length(bs)), ValListCtor::Nil()))),
            ..
        ],
        mems: map::update(mems, OptsMemAddr(opts), MemWriteSlice(map::get(mems, OptsMemAddr(opts)), ptr, bs)),
        status: Running(),
    };

    // Flat List -> [ValI32(ptr), ValI32(len)]
    cabi_lf_list: {
        k: [CabiLowerFlat(cid, opts, CTList(ety), CVList(elems)), ..],
        status: Running(),
    } => {
        k: [
            CabiAlloc(opts, CompTypeAlign(ety), CompValListLen(elems) * CompTypeSize(ety)),
            CabiLowerFlatListPtrCont(cid, opts, ety, elems, CompValListLen(elems)),
            ..
        ],
        status: Running(),
    };

    cabi_lf_list_ptr_cont: {
        k: [CabiPtr(eptr), CabiLowerFlatListPtrCont(cid, opts, ety, elems, len), ..],
        status: Running(),
    } => {
        k: [
            CabiStoreElems(cid, opts, eptr, ety, CompTypeSize(ety), elems),
            CabiLowerFlatListFinish(eptr, len),
            ..
        ],
        status: Running(),
    };

    cabi_lf_list_finish: {
        k: [CabiLowerFlatListFinish(eptr, len), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(eptr), ValListCtor::Cons(ValI32(len), ValListCtor::Nil()))), ..],
        status: Running(),
    };

    // Flat Record
    cabi_lf_record: {
        k: [CabiLowerFlat(cid, opts, CTRecord(ftys), CVRecord(fvals)), ..],
        status: Running(),
    } => {
        k: [CabiLowerFlatRecord(cid, opts, ftys, fvals, ValListCtor::Nil()), ..],
        status: Running(),
    };

    cabi_lf_record_done: {
        k: [CabiLowerFlatRecord(_, _, NamedCompTypeListCtor::Nil(), _, acc), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(acc), ..],
        status: Running(),
    };

    cabi_lf_record_step: {
        k: [CabiLowerFlatRecord(cid, opts, NamedCompTypeListCtor::Cons(NamedCompTypeCtor::Entry(n, ty), rest), fvals, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLowerFlat(cid, opts, ty, LookupRecordFieldVal(fvals, n)),
            CabiLowerFlatRecordStep(cid, opts, rest, fvals, acc),
            ..
        ],
        status: Running(),
    };

    cabi_lf_record_step_done: {
        k: [CabiFlatVals(vs), CabiLowerFlatRecordStep(cid, opts, rest, fvals, acc), ..],
        status: Running(),
    } => {
        k: [CabiLowerFlatRecord(cid, opts, rest, fvals, AppendValList(acc, vs)), ..],
        status: Running(),
    };

    // Flat Tuple
    cabi_lf_tuple: {
        k: [CabiLowerFlat(cid, opts, CTTuple(etys), CVTuple(evals)), ..],
        status: Running(),
    } => {
        k: [CabiLowerFlatList(cid, opts, etys, evals, ValListCtor::Nil()), ..],
        status: Running(),
    };

    cabi_lf_list_done: {
        k: [CabiLowerFlatList(_, _, CompTypeListCtor::Nil(), _, acc), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(acc), ..],
        status: Running(),
    };

    cabi_lf_list_step: {
        k: [CabiLowerFlatList(cid, opts, CompTypeListCtor::Cons(ty, rtys), CompValListCtor::Cons(v, rvals), acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLowerFlat(cid, opts, ty, v),
            CabiLowerFlatListStep(cid, opts, rtys, rvals, acc),
            ..
        ],
        status: Running(),
    };

    cabi_lf_list_step_done: {
        k: [CabiFlatVals(vs), CabiLowerFlatListStep(cid, opts, rtys, rvals, acc), ..],
        status: Running(),
    } => {
        k: [CabiLowerFlatList(cid, opts, rtys, rvals, AppendValList(acc, vs)), ..],
        status: Running(),
    };

    // Flat Enum & Flags
    #[k::requires(StrListIndexOf(names, cname, 0) >= 0)]
    cabi_lf_enum: {
        k: [CabiLowerFlat(_, _, CTEnum(names), CVEnum(cname)), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(StrListIndexOf(names, cname, 0)), ValListCtor::Nil())), ..],
        status: Running(),
    };

    cabi_lf_flags: {
        k: [CabiLowerFlat(_, _, CTFlags(all_names), CVFlags(set_names)), ..],
        status: Running(),
    } => {
        k: [
            CabiFlatVals(SplitFlagsWords(
                PackFlagsBits(all_names, set_names, 0, 0),
                NumFlagsWords(StrListLen(all_names)),
            )),
            ..
        ],
        status: Running(),
    };

    // Flat Option
    cabi_lf_option_none: {
        k: [CabiLowerFlat(_, _, CTOption(inner), CVOptionNone()), ..],
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(
                ValI32(0),
                CoerceLowerFlat(ValListCtor::Nil(), FlattenCompType(inner)),
            )),
            ..
        ],
        status: Running(),
    };

    cabi_lf_option_some: {
        k: [CabiLowerFlat(cid, opts, CTOption(inner), CVOptionSome(v)), ..],
        status: Running(),
    } => {
        k: [
            CabiLowerFlat(cid, opts, inner, v),
            CabiPrefixDiscCoerce(1, FlattenCompType(inner)),
            ..
        ],
        status: Running(),
    };

    // Flat Result
    cabi_lf_result_ok_none: {
        k: [CabiLowerFlat(_, _, CTResult(ok, err), CVResultOk(OptCompValCtor::OptNone())), ..],
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(
                ValI32(0),
                CoerceLowerFlat(ValListCtor::Nil(), JoinFlatTypeLists(FlattenOptCompType(ok), FlattenOptCompType(err))),
            )),
            ..
        ],
        status: Running(),
    };

    cabi_lf_result_ok_some: {
        k: [CabiLowerFlat(cid, opts, CTResult(OptCompTypeRecCtor::Some(ok_ty), err), CVResultOk(OptCompValCtor::OptSome(v))), ..],
        status: Running(),
    } => {
        k: [
            CabiLowerFlat(cid, opts, ok_ty, v),
            CabiPrefixDiscCoerce(0, JoinFlatTypeLists(FlattenCompType(ok_ty), FlattenOptCompType(err))),
            ..
        ],
        status: Running(),
    };

    cabi_lf_result_err_none: {
        k: [CabiLowerFlat(_, _, CTResult(ok, err), CVResultErr(OptCompValCtor::OptNone())), ..],
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(
                ValI32(1),
                CoerceLowerFlat(ValListCtor::Nil(), JoinFlatTypeLists(FlattenOptCompType(ok), FlattenOptCompType(err))),
            )),
            ..
        ],
        status: Running(),
    };

    cabi_lf_result_err_some: {
        k: [CabiLowerFlat(cid, opts, CTResult(ok, OptCompTypeRecCtor::Some(err_ty)), CVResultErr(OptCompValCtor::OptSome(v))), ..],
        status: Running(),
    } => {
        k: [
            CabiLowerFlat(cid, opts, err_ty, v),
            CabiPrefixDiscCoerce(1, JoinFlatTypeLists(FlattenOptCompType(ok), FlattenCompType(err_ty))),
            ..
        ],
        status: Running(),
    };

    // Flat Variant
    #[k::requires(VariantCaseIndex(cases, cname, 0) >= 0)]
    cabi_lf_variant_unit: {
        k: [CabiLowerFlat(_, _, CTVariant(cases), CVVariant(cname, OptCompValCtor::OptNone())), ..],
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(
                ValI32(VariantCaseIndex(cases, cname, 0)),
                CoerceLowerFlat(ValListCtor::Nil(), FlattenVariantPayloads(cases)),
            )),
            ..
        ],
        status: Running(),
    };

    #[k::requires(VariantCaseIndex(cases, cname, 0) >= 0)]
    cabi_lf_variant_payload: {
        k: [CabiLowerFlat(cid, opts, CTVariant(cases), CVVariant(cname, OptCompValCtor::OptSome(pv))), ..],
        status: Running(),
    } => {
        k: [
            CabiLowerFlatOptPayload(cid, opts, VariantCaseTypeAt(cases, VariantCaseIndex(cases, cname, 0)), pv),
            CabiPrefixDiscCoerce(VariantCaseIndex(cases, cname, 0), FlattenVariantPayloads(cases)),
            ..
        ],
        status: Running(),
    };

    cabi_prefix_disc_coerce: {
        k: [CabiFlatVals(vs), CabiPrefixDiscCoerce(disc, joined_tys), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(disc), CoerceLowerFlat(vs, joined_tys))), ..],
        status: Running(),
    };

    // Flat Resources (`own`, `borrow`)
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    cabi_lf_own: {
        k: [CabiLowerFlat(cid, _, CTOwn(res_id), CVOwn(rep)), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(
                ValI32(HandleAllocIdx(AllocHandle(map::get(cis, cid), rep, true, res_id))),
                ValListCtor::Nil(),
            )),
            ..
        ],
        compinsts: map::update(cis, cid, HandleAllocInst(AllocHandle(map::get(cis, cid), rep, true, res_id))),
        status: Running(),
    };

    #[k::rule(priority = 45)]
    #[k::requires(SafeIsResOwner(dtors, res_id, cid))]
    cabi_lf_borrow_owner: {
        k: [CabiLowerFlat(cid, _, CTBorrow(res_id), CVBorrow(rep)), ..],
        compresdtors: dtors,
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Cons(ValI32(rep), ValListCtor::Nil())), ..],
        compresdtors: dtors,
        status: Running(),
    };

    #[k::requires(map::in_keys(cid, cis) && !SafeIsResOwner(dtors, res_id, cid))]
    cabi_lf_borrow_foreign: {
        k: [CabiLowerFlat(cid, _, CTBorrow(res_id), CVBorrow(rep)), ..],
        compinsts: cis,
        compresdtors: dtors,
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(
                ValI32(HandleAllocIdx(AllocHandle(map::get(cis, cid), rep, false, res_id))),
                ValListCtor::Nil(),
            )),
            ..
        ],
        compinsts: map::update(cis, cid, HandleAllocInst(AllocHandle(map::get(cis, cid), rep, false, res_id))),
        compresdtors: dtors,
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_lf_trap: {
        k: [CabiLowerFlat(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("canonical ABI flat lower failed"), ..],
        status: Running(),
    };

    // =======================================================================
    // 6. Flat Lifting (`CabiLiftFlat` -> `CabiVal(v)`)
    // =======================================================================

    cabi_lift_bool: {
        k: [CabiLiftFlat(_, _, CTBool(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVBool(Chop32(x) != 0)), ..],
        status: Running(),
    };

    cabi_lift_s8: {
        k: [CabiLiftFlat(_, _, CTS8(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVS8(int::sign_extend_bit_range(x, 0, 8))), ..],
        status: Running(),
    };

    cabi_lift_u8: {
        k: [CabiLiftFlat(_, _, CTU8(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVU8(int::rem_euclid(x, 256))), ..],
        status: Running(),
    };

    cabi_lift_s16: {
        k: [CabiLiftFlat(_, _, CTS16(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVS16(int::sign_extend_bit_range(x, 0, 16))), ..],
        status: Running(),
    };

    cabi_lift_u16: {
        k: [CabiLiftFlat(_, _, CTU16(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVU16(int::rem_euclid(x, 65536))), ..],
        status: Running(),
    };

    cabi_lift_s32: {
        k: [CabiLiftFlat(_, _, CTS32(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVS32(Signed32(x))), ..],
        status: Running(),
    };

    cabi_lift_u32: {
        k: [CabiLiftFlat(_, _, CTU32(), ValListCtor::Cons(ValI32(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVU32(Chop32(x))), ..],
        status: Running(),
    };

    cabi_lift_s64: {
        k: [CabiLiftFlat(_, _, CTS64(), ValListCtor::Cons(ValI64(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVS64(Signed64(x))), ..],
        status: Running(),
    };

    cabi_lift_u64: {
        k: [CabiLiftFlat(_, _, CTU64(), ValListCtor::Cons(ValI64(x), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVU64(Chop64(x))), ..],
        status: Running(),
    };

    #[k::requires(IsValidChar(Chop32(cp)))]
    cabi_lift_char: {
        k: [CabiLiftFlat(_, _, CTChar(), ValListCtor::Cons(ValI32(cp), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVChar(Chop32(cp))), ..],
        status: Running(),
    };

    // Flat String (UTF-8)
    #[k::requires(SafeMemValidFlatStr(mems, OptsMemAddr(opts), Chop32(ptr), Chop32(len)))]
    cabi_lift_string: {
        k: [CabiLiftFlat(_, opts, CTString(), ValListCtor::Cons(ValI32(ptr), ValListCtor::Cons(ValI32(len), _))), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiVal(CVString(MemReadSlice(map::get(mems, OptsMemAddr(opts)), Chop32(ptr), Chop32(len)))), ..],
        mems: mems,
        status: Running(),
    };

    // Flat List
    #[k::requires(
        int::rem_euclid(Chop32(ptr), CompTypeAlign(ety)) == 0
        && SafeMemFits(mems, OptsMemAddr(opts), Chop32(ptr), Chop32(len) * CompTypeSize(ety))
    )]
    cabi_lift_list: {
        k: [CabiLiftFlat(cid, opts, CTList(ety), ValListCtor::Cons(ValI32(ptr), ValListCtor::Cons(ValI32(len), _))), ..],
        mems: mems,
        status: Running(),
    } => {
        k: [CabiLoadListElems(cid, opts, Chop32(ptr), ety, CompTypeSize(ety), Chop32(len), CompValListCtor::Nil()), ..],
        mems: mems,
        status: Running(),
    };

    // Flat Record
    cabi_lift_record: {
        k: [CabiLiftFlat(cid, opts, CTRecord(ftys), vs), ..],
        status: Running(),
    } => {
        k: [CabiLiftFlatRecord(cid, opts, ftys, vs, CompFieldValListCtor::Nil()), ..],
        status: Running(),
    };

    cabi_lift_record_done: {
        k: [CabiLiftFlatRecord(_, _, NamedCompTypeListCtor::Nil(), _, acc), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVRecord(acc)), ..],
        status: Running(),
    };

    cabi_lift_record_step: {
        k: [CabiLiftFlatRecord(cid, opts, NamedCompTypeListCtor::Cons(NamedCompTypeCtor::Entry(n, ty), rest), vs, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlat(cid, opts, ty, ValListTake(FlatTypeListLen(FlattenCompType(ty)), vs)),
            CabiLiftFlatRecordStep(cid, opts, n, rest, ValListDrop(FlatTypeListLen(FlattenCompType(ty)), vs), acc),
            ..
        ],
        status: Running(),
    };

    cabi_lift_record_step_done: {
        k: [CabiVal(v), CabiLiftFlatRecordStep(cid, opts, n, rest, vs, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlatRecord(
                cid,
                opts,
                rest,
                vs,
                AppendCompFieldValList(acc, CompFieldValListCtor::Cons(CompFieldValCtor::Field(n, v), CompFieldValListCtor::Nil())),
            ),
            ..
        ],
        status: Running(),
    };

    // Flat Tuple
    cabi_lift_tuple: {
        k: [CabiLiftFlat(cid, opts, CTTuple(etys), vs), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlatList(cid, opts, etys, vs, CompValListCtor::Nil()),
            CabiPackCompValsToTuple(),
            ..
        ],
        status: Running(),
    };

    cabi_lift_list_done: {
        k: [CabiLiftFlatList(_, _, CompTypeListCtor::Nil(), _, acc), ..],
        status: Running(),
    } => {
        k: [CabiCompVals(acc), ..],
        status: Running(),
    };

    cabi_lift_list_step: {
        k: [CabiLiftFlatList(cid, opts, CompTypeListCtor::Cons(ty, rest), vs, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlat(cid, opts, ty, ValListTake(FlatTypeListLen(FlattenCompType(ty)), vs)),
            CabiLiftFlatListStep(cid, opts, rest, ValListDrop(FlatTypeListLen(FlattenCompType(ty)), vs), acc),
            ..
        ],
        status: Running(),
    };

    cabi_lift_list_step_done: {
        k: [CabiVal(v), CabiLiftFlatListStep(cid, opts, rest, vs, acc), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlatList(cid, opts, rest, vs, AppendCompValList(acc, CompValListCtor::Cons(v, CompValListCtor::Nil()))),
            ..
        ],
        status: Running(),
    };

    // Flat Enum & Flags
    #[k::requires(Chop32(d) < StrListLen(names))]
    cabi_lift_enum: {
        k: [CabiLiftFlat(_, _, CTEnum(names), ValListCtor::Cons(ValI32(d), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVEnum(StrListGet(names, Chop32(d)))), ..],
        status: Running(),
    };

    cabi_lift_flags: {
        k: [CabiLiftFlat(_, _, CTFlags(names), vs), ..],
        status: Running(),
    } => {
        k: [
            CabiVal(CVFlags(UnpackFlagsBits(
                names,
                JoinFlagsWords(vs, NumFlagsWords(StrListLen(names)), 0, 0),
                0,
            ))),
            ..
        ],
        status: Running(),
    };

    // Flat Option
    #[k::requires(Chop32(d) == 0)]
    cabi_lift_option_none: {
        k: [CabiLiftFlat(_, _, CTOption(_), ValListCtor::Cons(ValI32(d), _)), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVOptionNone()), ..],
        status: Running(),
    };

    #[k::requires(Chop32(d) == 1)]
    cabi_lift_option_some: {
        k: [CabiLiftFlat(cid, opts, CTOption(inner), ValListCtor::Cons(ValI32(d), rest)), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlat(cid, opts, inner, rest),
            CabiWrapOptionSome(),
            ..
        ],
        status: Running(),
    };

    // Flat Result
    #[k::requires(Chop32(d) == 0)]
    cabi_lift_result_ok: {
        k: [CabiLiftFlat(cid, opts, CTResult(ok, _), ValListCtor::Cons(ValI32(d), rest)), ..],
        status: Running(),
    } => {
        k: [CabiLiftFlatResultPayload(cid, opts, true, ok, rest), ..],
        status: Running(),
    };

    #[k::requires(Chop32(d) == 1)]
    cabi_lift_result_err: {
        k: [CabiLiftFlat(cid, opts, CTResult(_, err), ValListCtor::Cons(ValI32(d), rest)), ..],
        status: Running(),
    } => {
        k: [CabiLiftFlatResultPayload(cid, opts, false, err, rest), ..],
        status: Running(),
    };

    // Flat Variant
    #[k::requires(Chop32(d) < NamedOptCompTypeListLen(cases))]
    cabi_lift_variant: {
        k: [CabiLiftFlat(cid, opts, CTVariant(cases), ValListCtor::Cons(ValI32(d), rest)), ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlatVariantCase(
                cid,
                opts,
                VariantCaseNameAt(cases, Chop32(d)),
                VariantCaseTypeAt(cases, Chop32(d)),
                rest,
            ),
            ..
        ],
        status: Running(),
    };

    // Flat Resources (`own`, `borrow`)
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    cabi_lift_own: {
        k: [CabiLiftFlat(cid, _, CTOwn(res_id), ValListCtor::Cons(ValI32(h), _)), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CabiFinishHandleLift(cid, true, LiftOwnHandle(map::get(cis, cid), Chop32(h), res_id)), ..],
        compinsts: cis,
        status: Running(),
    };

    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    cabi_lift_borrow: {
        k: [CabiLiftFlat(cid, _, CTBorrow(res_id), ValListCtor::Cons(ValI32(h), _)), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CabiFinishHandleLift(cid, false, LiftBorrowHandle(map::get(cis, cid), Chop32(h), res_id)), ..],
        compinsts: cis,
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_lift_trap: {
        k: [CabiLiftFlat(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("canonical ABI flat lift failed"), ..],
        status: Running(),
    };

    // =======================================================================
    // 7. `CallCompFunc` (`canon lift` execution)
    // =======================================================================

    // Direct flat params (`<= MAX_FLAT_PARAMS`)
    #[k::requires(
        SafeCompFuncCanEnter(cfs, cis, faddr)
        && FlatTypeListLen(FlattenCompTypeList(CompFuncParamTypes(map::get(cfs, faddr)))) <= MAX_FLAT_PARAMS
    )]
    call_comp_func_flat_params: {
        k: [CallCompFunc(faddr, args), ..],
        compinsts: cis,
        compfuncs: cfs,
        status: Running(),
    } => {
        k: [
            CabiLowerFlatList(
                CompFuncCompId(map::get(cfs, faddr)),
                CompFuncOpts(map::get(cfs, faddr)),
                CompFuncParamTypes(map::get(cfs, faddr)),
                args,
                ValListCtor::Nil(),
            ),
            CabiLiftCallCore(
                CompFuncCompId(map::get(cfs, faddr)),
                CompFuncCoreAddr(map::get(cfs, faddr)),
                CompFuncResultTypes(map::get(cfs, faddr)),
                CompFuncOpts(map::get(cfs, faddr)),
            ),
            ..
        ],
        compinsts: map::update(
            cis,
            CompFuncCompId(map::get(cfs, faddr)),
            CompInstSetMayEnter(
                CompInstSetMayLeave(map::get(cis, CompFuncCompId(map::get(cfs, faddr))), false),
                false,
            ),
        ),
        compfuncs: cfs,
        status: Running(),
    };

    // Indirect params (`> MAX_FLAT_PARAMS`): allocate tuple in callee memory & pass ptr
    #[k::requires(
        SafeCompFuncCanEnter(cfs, cis, faddr)
        && FlatTypeListLen(FlattenCompTypeList(CompFuncParamTypes(map::get(cfs, faddr)))) > MAX_FLAT_PARAMS
    )]
    call_comp_func_indirect_params: {
        k: [CallCompFunc(faddr, args), ..],
        compinsts: cis,
        compfuncs: cfs,
        status: Running(),
    } => {
        k: [
            CabiAlloc(
                CompFuncOpts(map::get(cfs, faddr)),
                CompTypeAlign(CTTuple(CompFuncParamTypes(map::get(cfs, faddr)))),
                CompTypeSize(CTTuple(CompFuncParamTypes(map::get(cfs, faddr)))),
            ),
            CabiLiftStoreParamsCont(
                CompFuncCompId(map::get(cfs, faddr)),
                CompFuncCoreAddr(map::get(cfs, faddr)),
                CompFuncParamTypes(map::get(cfs, faddr)),
                args,
                CompFuncResultTypes(map::get(cfs, faddr)),
                CompFuncOpts(map::get(cfs, faddr)),
            ),
            ..
        ],
        compinsts: map::update(
            cis,
            CompFuncCompId(map::get(cfs, faddr)),
            CompInstSetMayEnter(
                CompInstSetMayLeave(map::get(cis, CompFuncCompId(map::get(cfs, faddr))), false),
                false,
            ),
        ),
        compfuncs: cfs,
        status: Running(),
    };

    #[k::rule(owise)]
    call_comp_func_trap: {
        k: [CallCompFunc(_, _), ..],
        status: Running(),
    } => {
        k: [Trap("cannot enter component instance"), ..],
        status: Running(),
    };

    cabi_lift_store_params_cont: {
        k: [CabiPtr(ptr), CabiLiftStoreParamsCont(cid, cfn, ptys, args, rtys, opts), ..],
        status: Running(),
    } => {
        k: [
            CabiStore(cid, opts, ptr, CTTuple(ptys), CVTuple(args)),
            CabiLiftStoreParamsDone(cid, cfn, rtys, opts, ptr),
            ..
        ],
        status: Running(),
    };

    cabi_lift_store_params_done: {
        k: [CabiLiftStoreParamsDone(cid, cfn, rtys, opts, ptr), ..],
        status: Running(),
    } => {
        k: [
            CabiFlatVals(ValListCtor::Cons(ValI32(ptr), ValListCtor::Nil())),
            CabiLiftCallCore(cid, cfn, rtys, opts),
            ..
        ],
        status: Running(),
    };

    // Invoke the lifted core function (set `may_leave = true` while inside core code!)
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    cabi_lift_call_core: {
        k: [CabiFlatVals(core_args), CabiLiftCallCore(cid, cfn, rtys, opts), ..],
        valstack: saved_stack,
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CallCoreAddr(cfn),
            CabiLiftAfterCore(cid, rtys, opts, saved_stack),
            ..
        ],
        valstack: PushValList(core_args, ValStackCtor::Empty()),
        compinsts: map::update(cis, cid, CompInstSetMayLeave(map::get(cis, cid), true)),
        status: Running(),
    };

    // After core function returns: flat results (`<= MAX_FLAT_RESULTS`)
    #[k::requires(
        map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid))
        && FlatTypeListLen(FlattenCompTypeList(rtys)) <= MAX_FLAT_RESULTS
    )]
    cabi_lift_after_core_flat: {
        k: [CabiLiftAfterCore(cid, rtys, opts, saved_stack), ..],
        valstack: s,
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CabiLiftFlatList(
                cid,
                opts,
                rtys,
                TakeStackVals(FlatTypeListLen(FlattenCompTypeList(rtys)), s, ValListCtor::Nil()),
                CompValListCtor::Nil(),
            ),
            CabiLiftPostReturn(cid, opts, TakeStackVals(FlatTypeListLen(FlattenCompTypeList(rtys)), s, ValListCtor::Nil())),
            CabiLiftFinishSavedStack(saved_stack),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        compinsts: map::update(cis, cid, CompInstSetMayLeave(map::get(cis, cid), false)),
        status: Running(),
    };

    // After core function returns: indirect results (`> MAX_FLAT_RESULTS`, single `i32` retptr)
    #[k::requires(
        map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid))
        && FlatTypeListLen(FlattenCompTypeList(rtys)) > MAX_FLAT_RESULTS
        && int::rem_euclid(Chop32(retptr), CompTypeAlign(CTTuple(rtys))) == 0
    )]
    cabi_lift_after_core_indirect: {
        k: [CabiLiftAfterCore(cid, rtys, opts, saved_stack), ..],
        valstack: [ValI32(retptr), _rest @ ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CabiLoad(cid, opts, Chop32(retptr), CTTuple(rtys)),
            CabiUnpackTupleToCompVals(),
            CabiLiftPostReturn(cid, opts, ValListCtor::Cons(ValI32(retptr), ValListCtor::Nil())),
            CabiLiftFinishSavedStack(saved_stack),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        compinsts: map::update(cis, cid, CompInstSetMayLeave(map::get(cis, cid), false)),
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_lift_after_core_trap: {
        k: [CabiLiftAfterCore(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("misaligned indirect return pointer"), ..],
        status: Running(),
    };

    cabi_unpack_tuple_to_comp_vals: {
        k: [CabiVal(CVTuple(vs)), CabiUnpackTupleToCompVals(), ..],
        status: Running(),
    } => {
        k: [CabiCompVals(vs), ..],
        status: Running(),
    };

    // Post-return hook (if present)
    #[k::requires(OptsPostReturnAddr(opts) >= 0)]
    cabi_lift_post_return_call: {
        k: [CabiCompVals(lifted), CabiLiftPostReturn(cid, opts, raw_res), CabiLiftFinishSavedStack(saved_stack), ..],
        valstack: _,
        status: Running(),
    } => {
        k: [
            CallCoreAddr(OptsPostReturnAddr(opts)),
            CabiLiftFinish(cid, lifted, saved_stack),
            ..
        ],
        valstack: PushValList(raw_res, ValStackCtor::Empty()),
        status: Running(),
    };

    #[k::requires(OptsPostReturnAddr(opts) < 0)]
    cabi_lift_post_return_skip: {
        k: [CabiCompVals(lifted), CabiLiftPostReturn(cid, opts, _), CabiLiftFinishSavedStack(saved_stack), ..],
        status: Running(),
    } => {
        k: [CabiLiftFinish(cid, lifted, saved_stack), ..],
        status: Running(),
    };

    // Finish `canon lift`: verify no borrowed handles remain, restore `may_enter = true` & `may_leave = true`!
    #[k::requires(
        map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid))
        && !CompInstHasBorrowedHandles(map::get(cis, cid))
    )]
    cabi_lift_finish_ok: {
        k: [CabiLiftFinish(cid, lifted, saved_stack), ..],
        valstack: _,
        compinsts: cis,
        status: Running(),
    } => {
        k: [CompReturn(lifted), ..],
        valstack: saved_stack,
        compinsts: map::update(
            cis,
            cid,
            CompInstSetMayEnter(CompInstSetMayLeave(map::get(cis, cid), true), true),
        ),
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_lift_finish_borrow_leak: {
        k: [CabiLiftFinish(_, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("borrow handles still remain"), ..],
        status: Running(),
    };

    // =======================================================================
    // 8. `CanonLowerFunc` (`canon lower` called from Core Wasm)
    // =======================================================================

    #[k::requires(SafeCanonLowerReady(cis, cfs, caller_cid, tfaddr))]
    canon_lower_enter: {
        k: [EnterCoreFunc(FuncInstCtor::CanonLowerFunc(caller_cid, tfaddr, opts, _)), ..],
        valstack: s,
        compinsts: cis,
        compfuncs: cfs,
        lenders: ls,
        status: Running(),
    } => {
        k: [
            CabiLowerDispatch(
                caller_cid,
                tfaddr,
                opts,
                CompFuncParamTypes(map::get(cfs, tfaddr)),
                CompFuncResultTypes(map::get(cfs, tfaddr)),
                s,
            ),
            TrapStopCtor::LendScope(caller_cid),
            ..
        ],
        valstack: s,
        compinsts: map::update(cis, caller_cid, CompInstSetMayLeave(map::get(cis, caller_cid), false)),
        compfuncs: cfs,
        lenders: LendStackCtor::Push(caller_cid, IntListCtor::Nil(), ls),
        status: Running(),
    };

    #[k::rule(owise)]
    canon_lower_enter_trap: {
        k: [EnterCoreFunc(FuncInstCtor::CanonLowerFunc(_, _, _, _)), ..],
        status: Running(),
    } => {
        k: [Trap("cannot leave component instance"), ..],
        status: Running(),
    };

    // Case A: flat params (<= 16), flat results (<= 1)
    #[k::requires(
        FlatTypeListLen(FlattenCompTypeList(ptys)) <= MAX_FLAT_PARAMS
        && FlatTypeListLen(FlattenCompTypeList(rtys)) <= MAX_FLAT_RESULTS
    )]
    cabi_lower_flat_flat: {
        k: [CabiLowerDispatch(ccid, tf, opts, ptys, rtys, s), ..],
        valstack: _,
        status: Running(),
    } => {
        k: [
            CabiLiftFlatList(
                ccid,
                opts,
                ptys,
                TakeStackVals(FlatTypeListLen(FlattenCompTypeList(ptys)), s, ValListCtor::Nil()),
                CompValListCtor::Nil(),
            ),
            CabiLowerInvokeTarget(
                ccid,
                tf,
                opts,
                rtys,
                -1,
                DropStackVals(FlatTypeListLen(FlattenCompTypeList(ptys)), s),
            ),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    // Case B: flat params (<= 16), indirect results (> 1): top of stack is `retptr`
    #[k::requires(
        FlatTypeListLen(FlattenCompTypeList(ptys)) <= MAX_FLAT_PARAMS
        && FlatTypeListLen(FlattenCompTypeList(rtys)) > MAX_FLAT_RESULTS
        && int::rem_euclid(Chop32(retptr), CompTypeAlign(CTTuple(rtys))) == 0
    )]
    cabi_lower_flat_indirect: {
        k: [CabiLowerDispatch(ccid, tf, opts, ptys, rtys, _), ..],
        valstack: [ValI32(retptr), rest @ ..],
        status: Running(),
    } => {
        k: [
            CabiLiftFlatList(
                ccid,
                opts,
                ptys,
                TakeStackVals(FlatTypeListLen(FlattenCompTypeList(ptys)), rest, ValListCtor::Nil()),
                CompValListCtor::Nil(),
            ),
            CabiLowerInvokeTarget(
                ccid,
                tf,
                opts,
                rtys,
                Chop32(retptr),
                DropStackVals(FlatTypeListLen(FlattenCompTypeList(ptys)), rest),
            ),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    // Case C: indirect params (> 16), flat results (<= 1): top of stack is `args_ptr`
    #[k::requires(
        FlatTypeListLen(FlattenCompTypeList(ptys)) > MAX_FLAT_PARAMS
        && FlatTypeListLen(FlattenCompTypeList(rtys)) <= MAX_FLAT_RESULTS
        && int::rem_euclid(Chop32(aptr), CompTypeAlign(CTTuple(ptys))) == 0
    )]
    cabi_lower_indirect_flat: {
        k: [CabiLowerDispatch(ccid, tf, opts, ptys, rtys, _), ..],
        valstack: [ValI32(aptr), rest @ ..],
        status: Running(),
    } => {
        k: [
            CabiLoad(ccid, opts, Chop32(aptr), CTTuple(ptys)),
            CabiUnpackTupleToCompVals(),
            CabiLowerInvokeTarget(ccid, tf, opts, rtys, -1, rest),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    // Case D: indirect params (> 16), indirect results (> 1): stack has [retptr, args_ptr, ..rest]
    #[k::requires(
        FlatTypeListLen(FlattenCompTypeList(ptys)) > MAX_FLAT_PARAMS
        && FlatTypeListLen(FlattenCompTypeList(rtys)) > MAX_FLAT_RESULTS
        && int::rem_euclid(Chop32(aptr), CompTypeAlign(CTTuple(ptys))) == 0
        && int::rem_euclid(Chop32(retptr), CompTypeAlign(CTTuple(rtys))) == 0
    )]
    cabi_lower_indirect_indirect: {
        k: [CabiLowerDispatch(ccid, tf, opts, ptys, rtys, _), ..],
        valstack: [ValI32(retptr), ValI32(aptr), rest @ ..],
        status: Running(),
    } => {
        k: [
            CabiLoad(ccid, opts, Chop32(aptr), CTTuple(ptys)),
            CabiUnpackTupleToCompVals(),
            CabiLowerInvokeTarget(ccid, tf, opts, rtys, Chop32(retptr), rest),
            ..
        ],
        valstack: ValStackCtor::Empty(),
        status: Running(),
    };

    #[k::rule(owise)]
    cabi_lower_dispatch_trap: {
        k: [CabiLowerDispatch(_, _, _, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("misaligned pointer in canon lower"), ..],
        status: Running(),
    };

    // Invoke target component function (restore caller `may_leave = true` during callee execution)
    #[k::requires(map::in_keys(ccid, cis) && k::is!(CompInst, map::get(cis, ccid)))]
    cabi_lower_invoke_target: {
        k: [CabiCompVals(args), CabiLowerInvokeTarget(ccid, tf, opts, rtys, retptr, saved_stack), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CallCompFunc(tf, args),
            CabiLowerAfterTarget(ccid, opts, rtys, retptr, saved_stack),
            ..
        ],
        compinsts: map::update(cis, ccid, CompInstSetMayLeave(map::get(cis, ccid), true)),
        status: Running(),
    };

    // Target returned: release this call's lent borrow counts, then lower results (flat)
    #[k::requires(
        map::in_keys(ccid, cis) && k::is!(CompInst, map::get(cis, ccid))
        && retptr < 0
    )]
    cabi_lower_after_target_flat: {
        k: [CompReturn(res_vals), CabiLowerAfterTarget(ccid, opts, rtys, retptr, saved_stack), TrapStopCtor::LendScope(_), ..],
        compinsts: cis,
        lenders: LendStackCtor::Push(_, lent_handles, rest_lenders),
        status: Running(),
    } => {
        k: [
            CabiLowerFlatList(ccid, opts, rtys, res_vals, ValListCtor::Nil()),
            CabiLowerPushFlatResults(ccid, saved_stack),
            ..
        ],
        compinsts: map::update(
            cis,
            ccid,
            CompInstSetMayLeave(CompInstReleaseLends(map::get(cis, ccid), lent_handles), false),
        ),
        lenders: rest_lenders,
        status: Running(),
    };

    // Target returned: release this call's lent borrow counts, then lower results into `retptr`
    #[k::requires(
        map::in_keys(ccid, cis) && k::is!(CompInst, map::get(cis, ccid))
        && retptr >= 0
    )]
    cabi_lower_after_target_indirect: {
        k: [CompReturn(res_vals), CabiLowerAfterTarget(ccid, opts, rtys, retptr, saved_stack), TrapStopCtor::LendScope(_), ..],
        compinsts: cis,
        lenders: LendStackCtor::Push(_, lent_handles, rest_lenders),
        status: Running(),
    } => {
        k: [
            CabiStore(ccid, opts, retptr, CTTuple(rtys), CVTuple(res_vals)),
            CabiLowerStoreResultsDone(ccid, saved_stack),
            ..
        ],
        compinsts: map::update(
            cis,
            ccid,
            CompInstSetMayLeave(CompInstReleaseLends(map::get(cis, ccid), lent_handles), false),
        ),
        lenders: rest_lenders,
        status: Running(),
    };

    // Trap unwinding past a `canon lower` lend scope: release this call's lent handles and pop frame.
    trap_unwind_lend_scope: {
        k: [Trap(msg), TrapStopCtor::LendScope(ccid), ..],
        compinsts: cis,
        lenders: LendStackCtor::Push(_, lent_handles, rest_lenders),
        status: Running(),
    } => {
        k: [Trap(msg), ..],
        compinsts: ReleaseLendsInMap(cis, ccid, lent_handles),
        lenders: rest_lenders,
        status: Running(),
    };

    trap_unwind_lend_scope_empty: {
        k: [Trap(msg), TrapStopCtor::LendScope(_), ..],
        lenders: LendStackCtor::Empty(),
        status: Running(),
    } => {
        k: [Trap(msg), ..],
        lenders: LendStackCtor::Empty(),
        status: Running(),
    };

    #[k::requires(map::in_keys(ccid, cis) && k::is!(CompInst, map::get(cis, ccid)))]
    cabi_lower_push_flat_results: {
        k: [CabiFlatVals(core_res), CabiLowerPushFlatResults(ccid, saved_stack), ..],
        valstack: _,
        compinsts: cis,
        status: Running(),
    } => {
        k: [..],
        valstack: PushValList(core_res, saved_stack),
        compinsts: map::update(cis, ccid, CompInstSetMayLeave(map::get(cis, ccid), true)),
        status: Running(),
    };

    #[k::requires(map::in_keys(ccid, cis) && k::is!(CompInst, map::get(cis, ccid)))]
    cabi_lower_store_results_done: {
        k: [CabiLowerStoreResultsDone(ccid, saved_stack), ..],
        valstack: _,
        compinsts: cis,
        status: Running(),
    } => {
        k: [..],
        valstack: saved_stack,
        compinsts: map::update(cis, ccid, CompInstSetMayLeave(map::get(cis, ccid), true)),
        status: Running(),
    };
}

// ---------------------------------------------------------------------------
// Small helper control items & CompFuncInst extractors
// ---------------------------------------------------------------------------

#[k::constructors(sort = ExecControl, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CanonAbiAuxControl {
    #[k::syntax("#cabiStoreOptPayload({comp_id}, {opts}, {ptr}, {opt_ty}, {val})")]
    CabiStoreOptPayload {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        opt_ty: OptCompTypeRec,
        val: CompVal,
    },
    #[k::syntax("#cabiLoadVariantCase({comp_id}, {opts}, {ptr}, {case_name}, {opt_ty})")]
    CabiLoadVariantCase {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        case_name: string::String,
        opt_ty: OptCompTypeRec,
    },
    #[k::syntax("#cabiLoadResultPayload({comp_id}, {opts}, {ptr}, {is_ok}, {opt_ty})")]
    CabiLoadResultPayload {
        comp_id: Int,
        opts: CanonOptRec,
        ptr: Int,
        is_ok: Bool,
        opt_ty: OptCompTypeRec,
    },
    #[k::syntax("#cabiLowerFlatOptPayload({comp_id}, {opts}, {opt_ty}, {val})")]
    CabiLowerFlatOptPayload {
        comp_id: Int,
        opts: CanonOptRec,
        opt_ty: OptCompTypeRec,
        val: CompVal,
    },
    #[k::syntax("#cabiLiftFlatResultPayload({comp_id}, {opts}, {is_ok}, {opt_ty}, {vals})")]
    CabiLiftFlatResultPayload {
        comp_id: Int,
        opts: CanonOptRec,
        is_ok: Bool,
        opt_ty: OptCompTypeRec,
        vals: ValList,
    },
    #[k::syntax("#cabiLiftFlatVariantCase({comp_id}, {opts}, {case_name}, {opt_ty}, {vals})")]
    CabiLiftFlatVariantCase {
        comp_id: Int,
        opts: CanonOptRec,
        case_name: string::String,
        opt_ty: OptCompTypeRec,
        vals: ValList,
    },
    #[k::syntax("#cabiFinishHandleLift({comp_id}, {is_own}, {res})")]
    CabiFinishHandleLift {
        comp_id: Int,
        is_own: Bool,
        res: HandleLiftRes,
    },
    #[k::syntax("#cabiPackCompValsToTuple")]
    CabiPackCompValsToTuple(),
    #[k::syntax("#cabiLiftFinishSavedStack({saved_stack})")]
    CabiLiftFinishSavedStack { saved_stack: ValStack },
}

#[k::function(total, internal)]
pub fn CompFuncIsValid(cf: Term<CompFuncInst>) -> Term<Bool>;

k::equations! {
    for CompFuncIsValid;
    cfiv_lift: CompFuncInstCtor::CanonLiftFunc(_, _, _, _) => true;
    #[k::equation(owise)]
    cfiv_other: _ => false;
}

#[k::function(total, internal)]
pub fn CompFuncCompId(cf: Term<CompFuncInst>) -> Term<Int>;

k::equations! {
    for CompFuncCompId;
    cfcid: CompFuncInstCtor::CanonLiftFunc(cid, _, _, _) => cid;
    #[k::equation(owise)]
    cfcid_other: _ => -1;
}

#[k::function(total, internal)]
pub fn CompFuncCoreAddr(cf: Term<CompFuncInst>) -> Term<Int>;

k::equations! {
    for CompFuncCoreAddr;
    cfca: CompFuncInstCtor::CanonLiftFunc(_, _, core_addr, _) => core_addr;
    #[k::equation(owise)]
    cfca_other: _ => -1;
}

#[k::function(total, internal)]
pub fn CompFuncOpts(cf: Term<CompFuncInst>) -> Term<CanonOptRec>;

k::equations! {
    for CompFuncOpts;
    cfo: CompFuncInstCtor::CanonLiftFunc(_, _, _, opts) => opts;
    #[k::equation(owise)]
    cfo_other: _ => CanonOptRecCtor::Opts(-1, -1, -1);
}

#[k::function(total, internal)]
pub fn CompFuncParamTypes(cf: Term<CompFuncInst>) -> Term<CompTypeList>;

k::equations! {
    for CompFuncParamTypes;
    cfpt: CompFuncInstCtor::CanonLiftFunc(_, CompTypeRecCtor::CTFunc(params, _), _, _) =>
        NamedCompTypesToList(params);
    #[k::equation(owise)]
    cfpt_other: _ => CompTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn CompFuncResultTypes(cf: Term<CompFuncInst>) -> Term<CompTypeList>;

k::equations! {
    for CompFuncResultTypes;
    cfrt: CompFuncInstCtor::CanonLiftFunc(_, CompTypeRecCtor::CTFunc(_, results), _, _) => results;
    #[k::equation(owise)]
    cfrt_other: _ => CompTypeListCtor::Nil();
}

k::rules! {
    for WasmMachine;
    use CanonAbiAuxControl::*;
    use CanonAbiControl::*;
    use CompValCtor::*;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;

    cabi_store_opt_some: {
        k: [CabiStoreOptPayload(cid, opts, ptr, OptCompTypeRecCtor::Some(ty), v), ..],
        status: Running(),
    } => {
        k: [CabiStore(cid, opts, ptr, ty, v), ..],
        status: Running(),
    };

    cabi_store_opt_none: {
        k: [CabiStoreOptPayload(_, _, _, OptCompTypeRecCtor::None(), _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Running(),
    };

    cabi_load_var_none: {
        k: [CabiLoadVariantCase(_, _, _, cname, OptCompTypeRecCtor::None()), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVVariant(cname, OptCompValCtor::OptNone())), ..],
        status: Running(),
    };

    cabi_load_var_some: {
        k: [CabiLoadVariantCase(cid, opts, ptr, cname, OptCompTypeRecCtor::Some(ty)), ..],
        status: Running(),
    } => {
        k: [CabiLoad(cid, opts, ptr, ty), CabiWrapVariant(cname), ..],
        status: Running(),
    };

    cabi_load_res_ok_none: {
        k: [CabiLoadResultPayload(_, _, _, true, OptCompTypeRecCtor::None()), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVResultOk(OptCompValCtor::OptNone())), ..],
        status: Running(),
    };

    cabi_load_res_ok_some: {
        k: [CabiLoadResultPayload(cid, opts, ptr, true, OptCompTypeRecCtor::Some(ty)), ..],
        status: Running(),
    } => {
        k: [CabiLoad(cid, opts, ptr, ty), CabiWrapResultOk(), ..],
        status: Running(),
    };

    cabi_load_res_err_none: {
        k: [CabiLoadResultPayload(_, _, _, false, OptCompTypeRecCtor::None()), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVResultErr(OptCompValCtor::OptNone())), ..],
        status: Running(),
    };

    cabi_load_res_err_some: {
        k: [CabiLoadResultPayload(cid, opts, ptr, false, OptCompTypeRecCtor::Some(ty)), ..],
        status: Running(),
    } => {
        k: [CabiLoad(cid, opts, ptr, ty), CabiWrapResultErr(), ..],
        status: Running(),
    };

    cabi_lf_opt_some: {
        k: [CabiLowerFlatOptPayload(cid, opts, OptCompTypeRecCtor::Some(ty), v), ..],
        status: Running(),
    } => {
        k: [CabiLowerFlat(cid, opts, ty, v), ..],
        status: Running(),
    };

    cabi_lf_opt_none: {
        k: [CabiLowerFlatOptPayload(_, _, OptCompTypeRecCtor::None(), _), ..],
        status: Running(),
    } => {
        k: [CabiFlatVals(ValListCtor::Nil()), ..],
        status: Running(),
    };

    cabi_lift_res_ok_none: {
        k: [CabiLiftFlatResultPayload(_, _, true, OptCompTypeRecCtor::None(), _), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVResultOk(OptCompValCtor::OptNone())), ..],
        status: Running(),
    };

    cabi_lift_res_ok_some: {
        k: [CabiLiftFlatResultPayload(cid, opts, true, OptCompTypeRecCtor::Some(ty), vs), ..],
        status: Running(),
    } => {
        k: [CabiLiftFlat(cid, opts, ty, CoerceLiftFlat(vs, FlattenCompType(ty))), CabiWrapResultOk(), ..],
        status: Running(),
    };

    cabi_lift_res_err_none: {
        k: [CabiLiftFlatResultPayload(_, _, false, OptCompTypeRecCtor::None(), _), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVResultErr(OptCompValCtor::OptNone())), ..],
        status: Running(),
    };

    cabi_lift_res_err_some: {
        k: [CabiLiftFlatResultPayload(cid, opts, false, OptCompTypeRecCtor::Some(ty), vs), ..],
        status: Running(),
    } => {
        k: [CabiLiftFlat(cid, opts, ty, CoerceLiftFlat(vs, FlattenCompType(ty))), CabiWrapResultErr(), ..],
        status: Running(),
    };

    cabi_lift_var_none: {
        k: [CabiLiftFlatVariantCase(_, _, cname, OptCompTypeRecCtor::None(), _), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVVariant(cname, OptCompValCtor::OptNone())), ..],
        status: Running(),
    };

    cabi_lift_var_some: {
        k: [CabiLiftFlatVariantCase(cid, opts, cname, OptCompTypeRecCtor::Some(ty), vs), ..],
        status: Running(),
    } => {
        k: [CabiLiftFlat(cid, opts, ty, CoerceLiftFlat(vs, FlattenCompType(ty))), CabiWrapVariant(cname), ..],
        status: Running(),
    };

    cabi_finish_handle_lift_own_ok: {
        k: [CabiFinishHandleLift(cid, true, HandleLiftResCtor::Ok(new_inst, rep, _)), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CabiVal(CVOwn(rep)), ..],
        compinsts: map::update(cis, cid, new_inst),
        status: Running(),
    };

    cabi_finish_handle_lift_borrow_ok: {
        k: [CabiFinishHandleLift(cid, false, HandleLiftResCtor::Ok(new_inst, rep, h)), ..],
        compinsts: cis,
        lenders: ls,
        status: Running(),
    } => {
        k: [CabiVal(CVBorrow(rep)), ..],
        compinsts: map::update(cis, cid, new_inst),
        lenders: LendStackAddHandle(ls, cid, h),
        status: Running(),
    };

    cabi_finish_handle_lift_err: {
        k: [CabiFinishHandleLift(_, _, HandleLiftResCtor::Err(msg)), ..],
        status: Running(),
    } => {
        k: [Trap(msg), ..],
        status: Running(),
    };

    cabi_pack_comp_vals_to_tuple: {
        k: [CabiCompVals(vs), CabiPackCompValsToTuple(), ..],
        status: Running(),
    } => {
        k: [CabiVal(CVTuple(vs)), ..],
        status: Running(),
    };
}
