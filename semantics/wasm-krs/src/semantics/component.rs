//! WebAssembly Component Model instantiation, linking, aliases, type
//! resolution, and component-level invocation semantics.

use k::Term;
use k::builtin::{Bool, Int, Map, map, string};

use crate::component::canonicals::{
    CanonLiftExprSyntax, CanonLowerExprSyntax, CanonOptSyntax, CanonicalFieldSyntax,
    CompFuncRefSyntax, CoreFuncRefSyntax,
};
use crate::component::resources::{
    ResourceCanonicalField, ResourceHandleType, ResourceTypeBound, ResourceTypeDef,
};
use crate::component::structure::{
    CompAliasSyntax, CompAliasTargetSyntax, CompInlineExportSyntax, CompInstanceExportSyntax,
    CompInstantiateArgSyntax, CompInstantiateExprSyntax, CompItemRefSyntax, CompStartArgSyntax,
    CompStartResultSyntax, ComponentFieldSyntax, ComponentSyntax, CoreAliasTargetSyntax,
    CoreInstanceExportDescSyntax, CoreInstanceExportSyntax, CoreInstantiateArgSyntax,
    CoreInstantiateExprSyntax, OuterAliasTargetSyntax,
};
use crate::component::types::{
    CompDefinedTypeSyntax, CompExternDescSyntax, CompFuncTypeSyntax, CompParamSyntax,
    CompResultSyntax, PrimValTypeSyntax, RecordFieldSyntax, TypeBoundEqSyntax, VariantCaseSyntax,
};
use crate::component::{
    CanonLiftExpr, CanonLowerExpr, CanonOpts, CanonOptsSeq, CompAliasTarget, CompExternDesc,
    CompExternName, CompFuncSig, CompFuncSigSyntax, CompInlineExports, CompInlineExportsSeq,
    CompInstanceExport, CompInstanceExports, CompInstanceExportsSeq, CompInstantiateArg,
    CompInstantiateArgs, CompInstantiateArgsSeq, CompItemRef, CompParam, CompParams, CompParamsSeq,
    CompResult, CompResults, CompResultsSeq, CompStartArg, CompStartArgs, CompStartArgsSeq,
    CompStartResult, CompStartResults, CompStartResultsSeq, CompStartTailSyntax, CompTypeDef,
    CompValType, CompValTypes, CompValTypesSeq, ComponentField, ComponentFields,
    ComponentFieldsSeq, CoreAliasTarget, CoreInstanceExport, CoreInstanceExportDesc,
    CoreInstanceExports, CoreInstanceExportsSeq, CoreInstantiateArgs, CoreInstantiateArgsSeq,
    OuterAliasTarget, RecordField, RecordFields, RecordFieldsSeq, VariantCase, VariantCases,
    VariantCasesSeq,
};
use crate::core::CustomAnnotation;
use crate::core::mvp::{MvpExportDesc, MvpModule};
use crate::lexical::{Index, WasmString, WasmStrings, WasmStringsSeq};
use crate::semantics::canon_abi::{
    CanonAbiControl, OptsMemAddr, OptsPostReturnAddr, OptsReallocAddr,
};
use crate::semantics::core::CoreInstControl;
use crate::semantics::elaborate::{ElaborateModule, NormModule, NormModuleCtor, ResolveIndex};
use crate::semantics::tokens::{DecodeNat, DecodeWasmString, IdToString};
use crate::semantics::{
    AppendResultList, CanonOptRec, CanonOptRecCtor, CompExternVal, CompExternValCtor,
    CompFuncInstCtor, CompInst, CompInstCtor, CompTypeList, CompTypeListCtor, CompTypeRec,
    CompTypeRecCtor, CompVal, CompValCtor, CompValList, CompValListCtor, CompValListToResults,
    EmptyPool, ExecControl, ExecControlCtor, ExecStatusCtor, ExternVal, ExternValCtor,
    FuncInstCtor, ModInst, ModInstCtor, NamedCompTypeCtor, NamedCompTypeList,
    NamedCompTypeListCtor, NamedOptCompTypeCtor, NamedOptCompTypeList, NamedOptCompTypeListCtor,
    OptCompTypeRecCtor, RegInst, RegInstCtor, ResInfoCtor, ResultsToCompValList, StrList,
    StrListCtor, WasmMachine,
};

// ---------------------------------------------------------------------------
// Component Instantiation Environment Sorts
// ---------------------------------------------------------------------------

k::sorts! {
    // Core-level index spaces within a component being instantiated.
    CoreCompEnv: k::KResult;
    // Component-level index spaces within a component being instantiated.
    CompScopeEnv: k::KResult;
    // Outer enclosing environments (for `alias outer`).
    OuterCompEnvs: k::KResult;
    // Full environment of a component being instantiated.
    CompEnv: k::KResult;
    // Captured nested component definition (AST + lexical outer environments).
    CompDefRec: k::KResult;
}

#[k::constructors(sort = CoreCompEnv, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CoreCompEnvCtor {
    #[k::syntax("#coreCompEnv({mods}, {mod_ids}, {n_mods}, {insts}, {inst_ids}, {n_insts}, {funcs}, {func_ids}, {n_funcs}, {tables}, {table_ids}, {n_tables}, {mems}, {mem_ids}, {n_mems}, {globals}, {global_ids}, {n_globals}, {type_ids}, {n_types})")]
    CoreEnv {
        mods: Map<Int, NormModule>,
        mod_ids: Map<string::String, Int>,
        n_mods: Int,
        insts: Map<Int, Int>,
        inst_ids: Map<string::String, Int>,
        n_insts: Int,
        funcs: Map<Int, Int>,
        func_ids: Map<string::String, Int>,
        n_funcs: Int,
        tables: Map<Int, Int>,
        table_ids: Map<string::String, Int>,
        n_tables: Int,
        mems: Map<Int, Int>,
        mem_ids: Map<string::String, Int>,
        n_mems: Int,
        globals: Map<Int, Int>,
        global_ids: Map<string::String, Int>,
        n_globals: Int,
        type_ids: Map<string::String, Int>,
        n_types: Int,
    },
}

#[k::constructors(sort = CompScopeEnv, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompScopeEnvCtor {
    #[k::syntax("#compScopeEnv({types}, {type_ids}, {n_types}, {funcs}, {func_ids}, {n_funcs}, {vals}, {val_ids}, {n_vals}, {insts}, {inst_ids}, {n_insts}, {comps}, {comp_ids}, {n_comps})")]
    ScopeEnv {
        types: Map<Int, CompTypeRec>,
        type_ids: Map<string::String, Int>,
        n_types: Int,
        funcs: Map<Int, Int>,
        func_ids: Map<string::String, Int>,
        n_funcs: Int,
        vals: Map<Int, CompVal>,
        val_ids: Map<string::String, Int>,
        n_vals: Int,
        insts: Map<Int, Int>,
        inst_ids: Map<string::String, Int>,
        n_insts: Int,
        comps: Map<Int, CompDefRec>,
        comp_ids: Map<string::String, Int>,
        n_comps: Int,
    },
}

#[k::constructors(sort = OuterCompEnvs, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum OuterCompEnvsCtor {
    #[k::syntax(".OuterCompEnvs")] Nil(),
    #[k::syntax("#oenvCons({head}, {tail})")] Cons { head: CompEnv, tail: OuterCompEnvs },
}

#[k::constructors(sort = CompEnv, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompEnvCtor {
    #[k::syntax("#compEnv({core}, {comp}, {outers})")]
    Env {
        core: CoreCompEnv,
        comp: CompScopeEnv,
        outers: OuterCompEnvs,
    },
}

#[k::constructors(sort = CompDefRec, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompDefRecCtor {
    #[k::syntax("#compDefEmpty({outers})")] Empty { outers: OuterCompEnvs },
    #[k::syntax("#compDef({fields}, {outers})")] Def { fields: ComponentFields, outers: OuterCompEnvs },
}

// ---------------------------------------------------------------------------
// Environment Construction, Update & Lookup Helpers
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn EmptyCoreCompEnv() -> Term<CoreCompEnv> {
    CoreCompEnvCtor::CoreEnv(
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        0,
    )
}

#[k::function(total, internal)]
pub fn EmptyCompScopeEnv() -> Term<CompScopeEnv> {
    CompScopeEnvCtor::ScopeEnv(
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
        map::empty(),
        map::empty(),
        0,
    )
}

#[k::function(total, internal)]
pub fn EmptyCompEnv(outers: Term<OuterCompEnvs>) -> Term<CompEnv> {
    CompEnvCtor::Env(EmptyCoreCompEnv(), EmptyCompScopeEnv(), outers)
}

#[k::function(total, internal)]
pub fn CompEnvPushOuter(env: Term<CompEnv>) -> Term<OuterCompEnvs>;

k::equations! {
    for CompEnvPushOuter;
    cepo: CompEnvCtor::Env(c, s, outers) =>
        OuterCompEnvsCtor::Cons(CompEnvCtor::Env(c, s, outers), outers);
}

#[k::function(total, internal)]
pub fn CompBindOptId(
    name: Term<string::String>,
    idx: Term<Int>,
    ids: Term<Map<string::String, Int>>,
) -> Term<Map<string::String, Int>> {
    if name == "" {
        ids
    } else {
        map::update(ids, name, idx)
    }
}

#[k::function(total, internal)]
pub fn EnvAddCoreMod(
    env: Term<CompEnv>,
    name: Term<string::String>,
    m: Term<NormModule>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreMod;
    eacm: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
        m,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(map::update(ms, nm, m), CompBindOptId(name, nm, mids), nm + 1, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCoreInst(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreInst;
    eaci: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(ms, mids, nm, map::update(is, ni, addr), CompBindOptId(name, ni, iids), ni + 1, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCoreFunc(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreFunc;
    eacf: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, map::update(fs, nf, addr), CompBindOptId(name, nf, fids), nf + 1, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCoreTable(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreTable;
    eact: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, map::update(ts, nt, addr), CompBindOptId(name, nt, tids), nt + 1, mems, memids, nmem, gs, gids, ng, ctids, nct),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCoreMem(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreMem;
    eacmem: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, map::update(mems, nmem, addr), CompBindOptId(name, nmem, memids), nmem + 1, gs, gids, ng, ctids, nct),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCoreGlobal(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreGlobal;
    eacg: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, map::update(gs, ng, addr), CompBindOptId(name, ng, gids), ng + 1, ctids, nct),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCoreType(env: Term<CompEnv>, name: Term<string::String>) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreType;
    eacty: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, ctids, nct),
            comp,
            outers,
        ),
        name,
    ) => CompEnvCtor::Env(
        CoreCompEnvCtor::CoreEnv(ms, mids, nm, is, iids, ni, fs, fids, nf, ts, tids, nt, mems, memids, nmem, gs, gids, ng, CompBindOptId(name, nct, ctids), nct + 1),
        comp,
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCompType(
    env: Term<CompEnv>,
    name: Term<string::String>,
    ty: Term<CompTypeRec>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCompType;
    eactype: (
        CompEnvCtor::Env(
            core,
            CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, is, iids, ni, cs, cids, nc),
            outers,
        ),
        name,
        ty,
    ) => CompEnvCtor::Env(
        core,
        CompScopeEnvCtor::ScopeEnv(map::update(tys, nty, ty), CompBindOptId(name, nty, tids), nty + 1, fs, fids, nf, vs, vids, nv, is, iids, ni, cs, cids, nc),
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCompFunc(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCompFunc;
    eacfunc: (
        CompEnvCtor::Env(
            core,
            CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, is, iids, ni, cs, cids, nc),
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        core,
        CompScopeEnvCtor::ScopeEnv(tys, tids, nty, map::update(fs, nf, addr), CompBindOptId(name, nf, fids), nf + 1, vs, vids, nv, is, iids, ni, cs, cids, nc),
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCompVal(
    env: Term<CompEnv>,
    name: Term<string::String>,
    v: Term<CompVal>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCompVal;
    eacval: (
        CompEnvCtor::Env(
            core,
            CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, is, iids, ni, cs, cids, nc),
            outers,
        ),
        name,
        v,
    ) => CompEnvCtor::Env(
        core,
        CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, map::update(vs, nv, v), CompBindOptId(name, nv, vids), nv + 1, is, iids, ni, cs, cids, nc),
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddCompInst(
    env: Term<CompEnv>,
    name: Term<string::String>,
    addr: Term<Int>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddCompInst;
    eacinst: (
        CompEnvCtor::Env(
            core,
            CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, is, iids, ni, cs, cids, nc),
            outers,
        ),
        name,
        addr,
    ) => CompEnvCtor::Env(
        core,
        CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, map::update(is, ni, addr), CompBindOptId(name, ni, iids), ni + 1, cs, cids, nc),
        outers,
    );
}

#[k::function(total, internal)]
pub fn EnvAddNestedComp(
    env: Term<CompEnv>,
    name: Term<string::String>,
    def: Term<CompDefRec>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddNestedComp;
    eanc: (
        CompEnvCtor::Env(
            core,
            CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, is, iids, ni, cs, cids, nc),
            outers,
        ),
        name,
        def,
    ) => CompEnvCtor::Env(
        core,
        CompScopeEnvCtor::ScopeEnv(tys, tids, nty, fs, fids, nf, vs, vids, nv, is, iids, ni, map::update(cs, nc, def), CompBindOptId(name, nc, cids), nc + 1),
        outers,
    );
}

// -- Lookups in `CompEnv` --

#[k::function(total, internal)]
pub fn IndexNotInMap(idx: Term<Index>, ids: Term<Map<string::String, Int>>) -> Term<Bool>;

#[k::equation]
fn index_not_in_map_id(
    id: Term<crate::lexical::WasmId>,
    ids: Term<Map>,
    k::term![IndexNotInMap(id, ids)]: Term<Bool>,
) -> Term<Bool> {
    !map::in_keys(IdToString(id), ids)
}

#[k::equation(owise)]
fn index_not_in_map_other(
    idx: Term<Index>,
    ids: Term<Map>,
    k::term![IndexNotInMap(idx, ids)]: Term<Bool>,
) -> Term<Bool> {
    false
}

#[k::function(total, internal)]
pub fn EnvGetCoreMod(env: Term<CompEnv>, idx: Term<Index>) -> Term<NormModule>;

k::equations! {
    for EnvGetCoreMod;
    #[k::requires(IndexNotInMap(idx, mids))]
    egcm_outer: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(_, mids, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _),
            _,
            OuterCompEnvsCtor::Cons(parent, _),
        ),
        idx,
    ) => EnvGetCoreMod(parent, idx);
    #[k::equation(owise)]
    egcm: (
        CompEnvCtor::Env(
            CoreCompEnvCtor::CoreEnv(ms, mids, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _),
            _,
            _,
        ),
        idx,
    ) => LookupNormMod(ms, ResolveIndex(idx, mids));
}

#[k::function(total, internal)]
pub fn LookupNormMod(ms: Term<Map<Int, NormModule>>, k: Term<Int>) -> Term<NormModule>;

k::equations! {
    for LookupNormMod;
    #[k::requires(map::in_keys(k, ms) && k::is!(NormModule, map::get(ms, k)))]
    lnm_hit: (ms, k) => map::get(ms, k);
    #[k::equation(owise)]
    lnm_miss: (_, _) => NormModuleCtor::Module(
        "",
        map::empty(),
        crate::semantics::elaborate::NormImportListCtor::Nil(),
        crate::semantics::elaborate::NormFuncListCtor::Nil(),
        crate::semantics::elaborate::NormTableListCtor::Nil(),
        crate::semantics::elaborate::NormMemListCtor::Nil(),
        crate::semantics::elaborate::NormGlobalListCtor::Nil(),
        crate::semantics::elaborate::NormExportListCtor::Nil(),
        -1,
        crate::semantics::elaborate::NormElemListCtor::Nil(),
        crate::semantics::elaborate::NormDataListCtor::Nil(),
    );
}

#[k::function(total, internal)]
pub fn LookupIntOrNeg(m: Term<Map<Int, Int>>, k: Term<Int>) -> Term<Int>;

k::equations! {
    for LookupIntOrNeg;
    #[k::requires(map::in_keys(k, m) && k::is!(Int, map::get(m, k)))]
    lion_hit: (m, k) => map::get(m, k);
    #[k::equation(owise)]
    lion_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn EnvGetCoreInst(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCoreInst;
    egci: (CompEnvCtor::Env(CoreCompEnvCtor::CoreEnv(_, _, _, is, iids, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _), _, _), idx) =>
        LookupIntOrNeg(is, ResolveIndex(idx, iids));
}

#[k::function(total, internal)]
pub fn EnvGetCoreFunc(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCoreFunc;
    egcf: (CompEnvCtor::Env(CoreCompEnvCtor::CoreEnv(_, _, _, _, _, _, fs, fids, _, _, _, _, _, _, _, _, _, _, _, _), _, _), idx) =>
        LookupIntOrNeg(fs, ResolveIndex(idx, fids));
}

#[k::function(total, internal)]
pub fn EnvGetCoreTable(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCoreTable;
    egct: (CompEnvCtor::Env(CoreCompEnvCtor::CoreEnv(_, _, _, _, _, _, _, _, _, ts, tids, _, _, _, _, _, _, _, _, _), _, _), idx) =>
        LookupIntOrNeg(ts, ResolveIndex(idx, tids));
}

#[k::function(total, internal)]
pub fn EnvGetCoreMem(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCoreMem;
    egcmem: (CompEnvCtor::Env(CoreCompEnvCtor::CoreEnv(_, _, _, _, _, _, _, _, _, _, _, _, mems, memids, _, _, _, _, _, _), _, _), idx) =>
        LookupIntOrNeg(mems, ResolveIndex(idx, memids));
}

#[k::function(total, internal)]
pub fn EnvGetCoreGlobal(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCoreGlobal;
    egcg: (CompEnvCtor::Env(CoreCompEnvCtor::CoreEnv(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, gs, gids, _, _, _), _, _), idx) =>
        LookupIntOrNeg(gs, ResolveIndex(idx, gids));
}

#[k::function(total, internal)]
pub fn LookupCompType(tys: Term<Map<Int, CompTypeRec>>, k: Term<Int>) -> Term<CompTypeRec>;

k::equations! {
    for LookupCompType;
    #[k::requires(map::in_keys(k, tys) && k::is!(CompTypeRec, map::get(tys, k)))]
    lct_hit: (tys, k) => map::get(tys, k);
    #[k::equation(owise)]
    lct_miss: (_, _) => CompTypeRecCtor::CTOpaque();
}

#[k::function(total, internal)]
pub fn EnvGetCompType(env: Term<CompEnv>, idx: Term<Index>) -> Term<CompTypeRec>;

k::equations! {
    for EnvGetCompType;
    #[k::requires(IndexNotInMap(idx, tids))]
    egcty_outer: (
        CompEnvCtor::Env(
            _,
            CompScopeEnvCtor::ScopeEnv(_, tids, _, _, _, _, _, _, _, _, _, _, _, _, _),
            OuterCompEnvsCtor::Cons(parent, _),
        ),
        idx,
    ) => EnvGetCompType(parent, idx);
    #[k::equation(owise)]
    egcty: (
        CompEnvCtor::Env(
            _,
            CompScopeEnvCtor::ScopeEnv(tys, tids, _, _, _, _, _, _, _, _, _, _, _, _, _),
            _,
        ),
        idx,
    ) => LookupCompType(tys, ResolveIndex(idx, tids));
}

#[k::function(total, internal)]
pub fn EnvGetCompFunc(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCompFunc;
    egcfunc: (CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(_, _, _, fs, fids, _, _, _, _, _, _, _, _, _, _), _), idx) =>
        LookupIntOrNeg(fs, ResolveIndex(idx, fids));
}

#[k::function(total, internal)]
pub fn LookupCompVal(vs: Term<Map<Int, CompVal>>, k: Term<Int>) -> Term<CompVal>;

k::equations! {
    for LookupCompVal;
    #[k::requires(map::in_keys(k, vs) && k::is!(CompVal, map::get(vs, k)))]
    lcv_hit: (vs, k) => map::get(vs, k);
    #[k::equation(owise)]
    lcv_miss: (_, _) => CompValCtor::CVU32(0);
}

#[k::function(total, internal)]
pub fn EnvGetCompVal(env: Term<CompEnv>, idx: Term<Index>) -> Term<CompVal>;

k::equations! {
    for EnvGetCompVal;
    egcv: (CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(_, _, _, _, _, _, vs, vids, _, _, _, _, _, _, _), _), idx) =>
        LookupCompVal(vs, ResolveIndex(idx, vids));
}

#[k::function(total, internal)]
pub fn EnvGetCompInst(env: Term<CompEnv>, idx: Term<Index>) -> Term<Int>;

k::equations! {
    for EnvGetCompInst;
    egcinst: (CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(_, _, _, _, _, _, _, _, _, is, iids, _, _, _, _), _), idx) =>
        LookupIntOrNeg(is, ResolveIndex(idx, iids));
}

#[k::function(total, internal)]
pub fn LookupCompDef(cs: Term<Map<Int, CompDefRec>>, k: Term<Int>) -> Term<CompDefRec>;

k::equations! {
    for LookupCompDef;
    #[k::requires(map::in_keys(k, cs) && k::is!(CompDefRec, map::get(cs, k)))]
    lcd_hit: (cs, k) => map::get(cs, k);
    #[k::equation(owise)]
    lcd_miss: (_, _) => CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil());
}

#[k::function(total, internal)]
pub fn EnvGetNestedComp(env: Term<CompEnv>, idx: Term<Index>) -> Term<CompDefRec>;

k::equations! {
    for EnvGetNestedComp;
    #[k::requires(IndexNotInMap(idx, cids))]
    egnc_outer: (
        CompEnvCtor::Env(
            _,
            CompScopeEnvCtor::ScopeEnv(_, _, _, _, _, _, _, _, _, _, _, _, _, cids, _),
            OuterCompEnvsCtor::Cons(parent, _),
        ),
        idx,
    ) => EnvGetNestedComp(parent, idx);
    #[k::equation(owise)]
    egnc: (
        CompEnvCtor::Env(
            _,
            CompScopeEnvCtor::ScopeEnv(_, _, _, _, _, _, _, _, _, _, _, _, cs, cids, _),
            _,
        ),
        idx,
    ) => LookupCompDef(cs, ResolveIndex(idx, cids));
}

#[k::function(total, internal)]
pub fn EnvGetLastCompItem(env: Term<CompEnv>, kind: Term<Int>) -> Term<CompExternVal>;

k::equations! {
    for EnvGetLastCompItem;
    eglc_cm: (
        CompEnvCtor::Env(CoreCompEnvCtor::CoreEnv(ms, _, nm, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _), _, _),
        0,
    ) => CompExternValCtor::CExtCoreMod(LookupNormMod(ms, nm - 1));
    eglc_f: (
        CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(_, _, _, fs, _, nf, _, _, _, _, _, _, _, _, _), _),
        1,
    ) => CompExternValCtor::CExtFunc(LookupIntOrNeg(fs, nf - 1));
    eglc_t: (
        CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(tys, _, nty, _, _, _, _, _, _, _, _, _, _, _, _), _),
        3,
    ) => CompExternValCtor::CExtType(LookupCompType(tys, nty - 1));
    eglc_i: (
        CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(_, _, _, _, _, _, _, _, _, is, _, ni, _, _, _), _),
        4,
    ) => CompExternValCtor::CExtInst(LookupIntOrNeg(is, ni - 1));
    eglc_c: (
        CompEnvCtor::Env(_, CompScopeEnvCtor::ScopeEnv(_, _, _, _, _, _, _, _, _, _, _, _, cs, _, nc), _),
        5,
    ) => CompDefToExternVal(LookupCompDef(cs, nc - 1));
    #[k::equation(owise)]
    eglc_o: (_, _) => CompExternValCtor::CExtType(CompTypeRecCtor::CTOpaque());
}

#[k::function(total, internal)]
pub fn WalkOuterEnv(env: Term<CompEnv>, count: Term<Int>) -> Term<CompEnv>;

k::equations! {
    for WalkOuterEnv;
    #[k::requires(count <= 0)]
    woe_zero: (env, count) => env;
    #[k::requires(count > 0)]
    woe_step: (CompEnvCtor::Env(_, _, OuterCompEnvsCtor::Cons(parent, _)), count) =>
        WalkOuterEnv(parent, count - 1);
    #[k::equation(owise)]
    woe_fallback: (env, _) => env;
}

#[k::function(total, internal)]
pub fn OuterCountToInt(idx: Term<Index>) -> Term<Int>;

#[k::equation]
fn octi_nat(n: Term<crate::lexical::NatLit>, k::term![OuterCountToInt(n)]: Term<Int>) -> Term<Int> {
    DecodeNat(n)
}

#[k::equation(owise)]
fn octi_other(idx: Term<Index>, k::term![OuterCountToInt(idx)]: Term<Int>) -> Term<Int> {
    1
}

#[k::function(total, internal)]
pub fn ExtractResourceId(ty: Term<CompTypeRec>) -> Term<Int>;

k::equations! {
    for ExtractResourceId;
    erid_res: CompTypeRecCtor::CTResource(id) => id;
    #[k::equation(owise)]
    erid_other: _ => -1;
}

// ---------------------------------------------------------------------------
// Extern Name, Type, Options & Argument Decoding
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn DecodeCompExternName(name: Term<CompExternName>) -> Term<string::String>;

k::equations! {
    for DecodeCompExternName;
    #[k::requires(k::is!(WasmString, s))]
    dcen_str: s => DecodeWasmString(s);
    #[k::equation(owise)]
    dcen_other: _ => "";
}

#[k::function(total, internal)]
pub fn DecodeWasmStringsToStrList(ws: Term<WasmStrings>) -> Term<StrList>;

k::equations! {
    for DecodeWasmStringsToStrList;
    #[k::requires(k::is!(WasmString, s))]
    dwstsl_one: s => StrListCtor::Cons(DecodeWasmString(s), StrListCtor::Nil());
    dwstsl_cons: WasmStringsSeq::Cons(h, t) =>
        StrListCtor::Cons(DecodeWasmString(h), DecodeWasmStringsToStrList(t));
    #[k::equation(owise)]
    dwstsl_other: _ => StrListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveCompValType(vt: Term<CompValType>, env: Term<CompEnv>) -> Term<CompTypeRec>;

k::equations! {
    for ResolveCompValType;
    use CompDefinedTypeSyntax::*;
    use CompTypeRecCtor::*;
    use PrimValTypeSyntax::*;
    use ResourceHandleType::*;

    rcvt_bool:   (Bool(), _) => CTBool();
    rcvt_s8:     (S8(), _) => CTS8();
    rcvt_u8:     (U8(), _) => CTU8();
    rcvt_s16:    (S16(), _) => CTS16();
    rcvt_u16:    (U16(), _) => CTU16();
    rcvt_s32:    (S32(), _) => CTS32();
    rcvt_u32:    (U32(), _) => CTU32();
    rcvt_s64:    (S64(), _) => CTS64();
    rcvt_u64:    (U64(), _) => CTU64();
    rcvt_char:   (Char(), _) => CTChar();
    rcvt_str:    (String(), _) => CTString();
    rcvt_rec:    (Record(fs), env) => CTRecord(ResolveRecordFields(fs, env));
    rcvt_var:    (Variant(cs), env) => CTVariant(ResolveVariantCases(cs, env));
    rcvt_list:   (List(el), env) => CTList(ResolveCompValType(el, env));
    rcvt_tup:    (Tuple(els), env) => CTTuple(ResolveCompValTypes(els, env));
    rcvt_flags:  (Flags(ns), _) => CTFlags(DecodeWasmStringsToStrList(ns));
    rcvt_enum:   (Enum(ns), _) => CTEnum(DecodeWasmStringsToStrList(ns));
    rcvt_opt:    (Option(inner), env) => CTOption(ResolveCompValType(inner, env));
    rcvt_res_e:  (ResultEmpty(), _) => CTResult(OptCompTypeRecCtor::None(), OptCompTypeRecCtor::None());
    rcvt_res_ok: (ResultOk(ok), env) =>
        CTResult(OptCompTypeRecCtor::Some(ResolveCompValType(ok, env)), OptCompTypeRecCtor::None());
    rcvt_res_er: (ResultErr(err), env) =>
        CTResult(OptCompTypeRecCtor::None(), OptCompTypeRecCtor::Some(ResolveCompValType(err, env)));
    rcvt_res_oe: (ResultOkErr(ok, err), env) =>
        CTResult(
            OptCompTypeRecCtor::Some(ResolveCompValType(ok, env)),
            OptCompTypeRecCtor::Some(ResolveCompValType(err, env)),
        );
    rcvt_own:    (Own(ridx), env) => CTOwn(ExtractResourceId(EnvGetCompType(env, ridx)));
    rcvt_borrow: (Borrow(ridx), env) => CTBorrow(ExtractResourceId(EnvGetCompType(env, ridx)));
    #[k::requires(k::is!(Index, idx))]
    rcvt_idx:    (idx, env) => EnvGetCompType(env, idx);
    #[k::equation(owise)]
    rcvt_other:  (_, _) => CTOpaque();
}

#[k::function(total, internal)]
pub fn ResolveRecordFields(fs: Term<RecordFields>, env: Term<CompEnv>) -> Term<NamedCompTypeList>;

k::equations! {
    for ResolveRecordFields;
    rrf_cons: (RecordFieldsSeq::Cons(h, t), env) =>
        NamedCompTypeListCtor::Cons(ResolveSingleRecordField(h, env), ResolveRecordFields(t, env));
    #[k::requires(k::is!(RecordField, f))]
    rrf_one: (f, env) =>
        NamedCompTypeListCtor::Cons(ResolveSingleRecordField(f, env), NamedCompTypeListCtor::Nil());
    #[k::equation(owise)]
    rrf_other: (_, _) => NamedCompTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveSingleRecordField(
    f: Term<RecordField>,
    env: Term<CompEnv>,
) -> Term<crate::semantics::NamedCompType>;

k::equations! {
    for ResolveSingleRecordField;
    rsrf: (RecordFieldSyntax::Field(n, vt), env) =>
        NamedCompTypeCtor::Entry(DecodeWasmString(n), ResolveCompValType(vt, env));
}

#[k::function(total, internal)]
pub fn ResolveVariantCases(
    cs: Term<VariantCases>,
    env: Term<CompEnv>,
) -> Term<NamedOptCompTypeList>;

k::equations! {
    for ResolveVariantCases;
    rvc_cons: (VariantCasesSeq::Cons(h, t), env) =>
        NamedOptCompTypeListCtor::Cons(ResolveSingleVariantCase(h, env), ResolveVariantCases(t, env));
    #[k::requires(k::is!(VariantCase, c))]
    rvc_one: (c, env) =>
        NamedOptCompTypeListCtor::Cons(ResolveSingleVariantCase(c, env), NamedOptCompTypeListCtor::Nil());
    #[k::equation(owise)]
    rvc_other: (_, _) => NamedOptCompTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveSingleVariantCase(
    c: Term<VariantCase>,
    env: Term<CompEnv>,
) -> Term<crate::semantics::NamedOptCompType>;

k::equations! {
    for ResolveSingleVariantCase;
    rsvc_unit: (VariantCaseSyntax::Unit(n), _) =>
        NamedOptCompTypeCtor::Entry(DecodeWasmString(n), OptCompTypeRecCtor::None());
    rsvc_pay:  (VariantCaseSyntax::Payload(n, vt), env) =>
        NamedOptCompTypeCtor::Entry(DecodeWasmString(n), OptCompTypeRecCtor::Some(ResolveCompValType(vt, env)));
}

#[k::function(total, internal)]
pub fn ResolveCompValTypes(vts: Term<CompValTypes>, env: Term<CompEnv>) -> Term<CompTypeList>;

k::equations! {
    for ResolveCompValTypes;
    rcvts_cons: (CompValTypesSeq::Cons(h, t), env) =>
        CompTypeListCtor::Cons(ResolveCompValType(h, env), ResolveCompValTypes(t, env));
    #[k::requires(k::is!(CompValType, vt))]
    rcvts_one: (vt, env) =>
        CompTypeListCtor::Cons(ResolveCompValType(vt, env), CompTypeListCtor::Nil());
    #[k::equation(owise)]
    rcvts_other: (_, _) => CompTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveCompParams(ps: Term<CompParams>, env: Term<CompEnv>) -> Term<NamedCompTypeList>;

k::equations! {
    for ResolveCompParams;
    rcp_cons: (CompParamsSeq::Cons(h, t), env) =>
        NamedCompTypeListCtor::Cons(ResolveSingleCompParam(h, env), ResolveCompParams(t, env));
    #[k::requires(k::is!(CompParam, p))]
    rcp_one: (p, env) =>
        NamedCompTypeListCtor::Cons(ResolveSingleCompParam(p, env), NamedCompTypeListCtor::Nil());
    #[k::equation(owise)]
    rcp_other: (_, _) => NamedCompTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveSingleCompParam(
    p: Term<CompParam>,
    env: Term<CompEnv>,
) -> Term<crate::semantics::NamedCompType>;

k::equations! {
    for ResolveSingleCompParam;
    rscp: (CompParamSyntax::Param(n, vt), env) =>
        NamedCompTypeCtor::Entry(DecodeWasmString(n), ResolveCompValType(vt, env));
}

#[k::function(total, internal)]
pub fn ResolveCompResults(rs: Term<CompResults>, env: Term<CompEnv>) -> Term<CompTypeList>;

k::equations! {
    for ResolveCompResults;
    rcr_cons: (CompResultsSeq::Cons(h, t), env) =>
        CompTypeListCtor::Cons(ResolveSingleCompResult(h, env), ResolveCompResults(t, env));
    #[k::requires(k::is!(CompResult, r))]
    rcr_one: (r, env) =>
        CompTypeListCtor::Cons(ResolveSingleCompResult(r, env), CompTypeListCtor::Nil());
    #[k::equation(owise)]
    rcr_other: (_, _) => CompTypeListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveSingleCompResult(r: Term<CompResult>, env: Term<CompEnv>) -> Term<CompTypeRec>;

k::equations! {
    for ResolveSingleCompResult;
    rscr_u: (CompResultSyntax::Result(vt), env) => ResolveCompValType(vt, env);
    rscr_n: (CompResultSyntax::ResultNamed(_, vt), env) => ResolveCompValType(vt, env);
}

#[k::function(total, internal)]
pub fn ResolveCompFuncSig(sig: Term<CompFuncSig>, env: Term<CompEnv>) -> Term<CompTypeRec>;

k::equations! {
    for ResolveCompFuncSig;
    rcfs_both: (CompFuncSigSyntax::Both(ps, rs), env) =>
        CompTypeRecCtor::CTFunc(ResolveCompParams(ps, env), ResolveCompResults(rs, env));
    #[k::requires(k::is!(CompParams, ps))]
    rcfs_p: (ps, env) => CompTypeRecCtor::CTFunc(ResolveCompParams(ps, env), CompTypeListCtor::Nil());
    #[k::requires(k::is!(CompResults, rs))]
    rcfs_r: (rs, env) => CompTypeRecCtor::CTFunc(NamedCompTypeListCtor::Nil(), ResolveCompResults(rs, env));
    #[k::equation(owise)]
    rcfs_other: (_, _) => CompTypeRecCtor::CTFunc(NamedCompTypeListCtor::Nil(), CompTypeListCtor::Nil());
}

#[k::function(total, internal)]
pub fn ResolveCompTypeDef(def: Term<CompTypeDef>, env: Term<CompEnv>) -> Term<CompTypeRec>;

k::equations! {
    for ResolveCompTypeDef;
    rctd_fe: (CompFuncTypeSyntax::FuncEmpty(), _) =>
        CompTypeRecCtor::CTFunc(NamedCompTypeListCtor::Nil(), CompTypeListCtor::Nil());
    rctd_f: (CompFuncTypeSyntax::Func(sig), env) => ResolveCompFuncSig(sig, env);
    #[k::requires(k::is!(crate::component::CompDefinedType, dt))]
    rctd_dt: (dt, env) => ResolveCompValType(dt, env);
    #[k::equation(owise)]
    rctd_other: (_, _) => CompTypeRecCtor::CTOpaque();
}

// -- Core/Component Instantiation Argument & Inline Export Builders --

#[k::function(total, internal)]
pub fn ExtractCoreFuncAddr(v: Term<ExternVal>) -> Term<Int>;

k::equations! {
    for ExtractCoreFuncAddr;
    ecfa_core_f: ExternValCtor::ExtFunc(a) => a;
    #[k::equation(owise)]
    ecfa_core_o: _ => -1;
}

#[k::function(total, internal)]
pub fn ExtractCoreMemAddr(v: Term<ExternVal>) -> Term<Int>;

k::equations! {
    for ExtractCoreMemAddr;
    ecma_m: ExternValCtor::ExtMem(a) => a;
    #[k::equation(owise)]
    ecma_o: _ => -1;
}

#[k::function(total, internal)]
pub fn EnvAddCoreExportVal(env: Term<CompEnv>, val: Term<ExternVal>) -> Term<CompEnv>;

k::equations! {
    for EnvAddCoreExportVal;
    use ExternValCtor::*;
    eacev_f: (env, ExtFunc(a)) => EnvAddCoreFunc(env, "", a);
    eacev_t: (env, ExtTable(a)) => EnvAddCoreTable(env, "", a);
    eacev_m: (env, ExtMem(a)) => EnvAddCoreMem(env, "", a);
    eacev_g: (env, ExtGlobal(a)) => EnvAddCoreGlobal(env, "", a);
}

#[k::function(total, internal)]
pub fn LookupModInstExport(
    ms: Term<Map<Int, ModInst>>,
    mid: Term<Int>,
    ename: Term<string::String>,
) -> Term<ExternVal>;

k::equations! {
    for LookupModInstExport;
    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    lmie_hit: (ms, mid, ename) => ModInstGetExport(map::get(ms, mid), ename);
    #[k::equation(owise)]
    lmie_miss: (_, _, _) => ExternValCtor::ExtFunc(-1);
}

#[k::function(total, internal)]
pub fn LookupCompInstExport(
    cis: Term<Map<Int, CompInst>>,
    cid: Term<Int>,
    ename: Term<string::String>,
) -> Term<CompExternVal>;

k::equations! {
    for LookupCompInstExport;
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    lcie_hit: (cis, cid, ename) => CompInstGetExport(map::get(cis, cid), ename);
    #[k::equation(owise)]
    lcie_miss: (_, _, _) => CompExternValCtor::CExtType(CompTypeRecCtor::CTOpaque());
}

#[k::function(total, internal)]
pub fn BuildCoreInlineExports(
    exps: Term<CoreInstanceExports>,
    env: Term<CompEnv>,
    ms: Term<Map<Int, ModInst>>,
    acc: Term<Map<string::String, ExternVal>>,
) -> Term<Map<string::String, ExternVal>>;

k::equations! {
    for BuildCoreInlineExports;
    bcie_cons: (CoreInstanceExportsSeq::Cons(h, t), env, ms, acc) =>
        BuildCoreInlineExports(t, env, ms, AddSingleCoreInlineExport(h, env, ms, acc));
    #[k::requires(k::is!(CoreInstanceExport, e))]
    bcie_one: (e, env, ms, acc) => AddSingleCoreInlineExport(e, env, ms, acc);
    #[k::equation(owise)]
    bcie_other: (_, _, _, acc) => acc;
}

#[k::function(total, internal)]
pub fn AddSingleCoreInlineExport(
    exp: Term<CoreInstanceExport>,
    env: Term<CompEnv>,
    ms: Term<Map<Int, ModInst>>,
    acc: Term<Map<string::String, ExternVal>>,
) -> Term<Map<string::String, ExternVal>>;

k::equations! {
    for AddSingleCoreInlineExport;
    ascie: (CoreInstanceExportSyntax::Export(n, desc), env, ms, acc) =>
        map::update(acc, DecodeWasmString(n), ResolveCoreExportDesc(desc, env, ms));
}

#[k::function(total, internal)]
pub fn ResolveCoreExportDesc(
    desc: Term<CoreInstanceExportDesc>,
    env: Term<CompEnv>,
    ms: Term<Map<Int, ModInst>>,
) -> Term<ExternVal>;

k::equations! {
    for ResolveCoreExportDesc;
    use CoreInstanceExportDescSyntax::*;
    use MvpExportDesc::*;
    rced_f:  (Func(i), env, _) => ExternValCtor::ExtFunc(EnvGetCoreFunc(env, i));
    rced_t:  (Table(i), env, _) => ExternValCtor::ExtTable(EnvGetCoreTable(env, i));
    rced_m:  (Memory(i), env, _) => ExternValCtor::ExtMem(EnvGetCoreMem(env, i));
    rced_g:  (Global(i), env, _) => ExternValCtor::ExtGlobal(EnvGetCoreGlobal(env, i));
    rced_fa: (FuncAlias(inst, ename), env, ms) =>
        LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename));
    rced_ta: (TableAlias(inst, ename), env, ms) =>
        LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename));
    rced_ma: (MemoryAlias(inst, ename), env, ms) =>
        LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename));
    rced_ga: (GlobalAlias(inst, ename), env, ms) =>
        LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename));
    #[k::equation(owise)]
    rced_o:  (_, _, _) => ExternValCtor::ExtFunc(-1);
}

#[k::function(total, internal)]
pub fn EnvRecordCoreExportAliases(
    exps: Term<CoreInstanceExports>,
    env: Term<CompEnv>,
    ms: Term<Map<Int, ModInst>>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordCoreExportAliases;
    ercea_cons: (CoreInstanceExportsSeq::Cons(h, t), env, ms) =>
        EnvRecordCoreExportAliases(t, EnvRecordSingleCoreExportAlias(h, env, ms), ms);
    #[k::requires(k::is!(CoreInstanceExport, e))]
    ercea_one: (e, env, ms) => EnvRecordSingleCoreExportAlias(e, env, ms);
    #[k::equation(owise)]
    ercea_o: (_, env, _) => env;
}

#[k::function(total, internal)]
pub fn EnvRecordSingleCoreExportAlias(
    exp: Term<CoreInstanceExport>,
    env: Term<CompEnv>,
    ms: Term<Map<Int, ModInst>>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordSingleCoreExportAlias;
    use CoreInstanceExportDescSyntax::*;
    erscea_fa: (CoreInstanceExportSyntax::Export(_, FuncAlias(inst, ename)), env, ms) =>
        EnvAddCoreExportVal(env, LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)));
    erscea_ta: (CoreInstanceExportSyntax::Export(_, TableAlias(inst, ename)), env, ms) =>
        EnvAddCoreExportVal(env, LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)));
    erscea_ma: (CoreInstanceExportSyntax::Export(_, MemoryAlias(inst, ename)), env, ms) =>
        EnvAddCoreExportVal(env, LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)));
    erscea_ga: (CoreInstanceExportSyntax::Export(_, GlobalAlias(inst, ename)), env, ms) =>
        EnvAddCoreExportVal(env, LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)));
    #[k::equation(owise)]
    erscea_o: (_, env, _) => env;
}

#[k::function(total, internal)]
pub fn ResolveCompItemRef(
    item: Term<CompItemRef>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
) -> Term<CompExternVal>;

k::equations! {
    for ResolveCompItemRef;
    use CompExternValCtor::*;
    use CompItemRefSyntax::*;

    rcir_cm:  (CoreModule(i), env, _) => CExtCoreMod(EnvGetCoreMod(env, i));
    rcir_f:   (Func(i), env, _) => CExtFunc(EnvGetCompFunc(env, i));
    rcir_v:   (Value(i), env, _) => CExtVal(EnvGetCompVal(env, i));
    rcir_t:   (Type(i), env, _) => CExtType(EnvGetCompType(env, i));
    rcir_i:   (Instance(i), env, _) => CExtInst(EnvGetCompInst(env, i));
    rcir_c:   (Component(i), env, _) => CompDefToExternVal(EnvGetNestedComp(env, i));
    rcir_cma: (CoreModuleAlias(inst, ename), env, cis) =>
        LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename));
    rcir_fa:  (FuncAlias(inst, ename), env, cis) =>
        LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename));
    rcir_va:  (ValueAlias(inst, ename), env, cis) =>
        LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename));
    rcir_ta:  (TypeAlias(inst, ename), env, cis) =>
        LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename));
    rcir_ia:  (InstanceAlias(inst, ename), env, cis) =>
        LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename));
    rcir_ca:  (ComponentAlias(inst, ename), env, cis) =>
        LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename));
}

#[k::function(total, internal)]
pub fn EnvRecordItemRefAlias(
    item: Term<CompItemRef>,
    val: Term<CompExternVal>,
    env: Term<CompEnv>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordItemRefAlias;
    use CompItemRefSyntax::*;
    erira_cm: (CoreModuleAlias(_, _), val, env) => EnvAddExportedItem(env, "", val);
    erira_f:  (FuncAlias(_, _), val, env) => EnvAddExportedItem(env, "", val);
    erira_v:  (ValueAlias(_, _), val, env) => EnvAddExportedItem(env, "", val);
    erira_t:  (TypeAlias(_, _), val, env) => EnvAddExportedItem(env, "", val);
    erira_i:  (InstanceAlias(_, _), val, env) => EnvAddExportedItem(env, "", val);
    erira_c:  (ComponentAlias(_, _), val, env) => EnvAddExportedItem(env, "", val);
    #[k::equation(owise)]
    erira_o:  (_, _, env) => env;
}

#[k::function(total, internal)]
pub fn CompDefToExternVal(def: Term<CompDefRec>) -> Term<CompExternVal>;

k::equations! {
    for CompDefToExternVal;
    cdtev_e: CompDefRecCtor::Empty(_) => CompExternValCtor::CExtCompEmpty();
    cdtev_d: CompDefRecCtor::Def(fs, _) => CompExternValCtor::CExtComp(fs);
}

#[k::function(total, internal)]
pub fn BuildCompInstArgMap(
    args: Term<CompInstantiateArgs>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
    acc: Term<Map<string::String, CompExternVal>>,
) -> Term<Map<string::String, CompExternVal>>;

k::equations! {
    for BuildCompInstArgMap;
    bciam_c: (CompInstantiateArgsSeq::Cons(h, t), env, cis, acc) =>
        BuildCompInstArgMap(t, env, cis, AddSingleCompInstArg(h, env, cis, acc));
    #[k::requires(k::is!(CompInstantiateArg, a))]
    bciam_1: (a, env, cis, acc) => AddSingleCompInstArg(a, env, cis, acc);
    #[k::equation(owise)]
    bciam_o: (_, _, _, acc) => acc;
}

#[k::function(total, internal)]
pub fn AddSingleCompInstArg(
    arg: Term<CompInstantiateArg>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
    acc: Term<Map<string::String, CompExternVal>>,
) -> Term<Map<string::String, CompExternVal>>;

k::equations! {
    for AddSingleCompInstArg;
    ascia_c: (CompInstantiateArgSyntax::With(n, item), env, cis, acc) =>
        map::update(acc, DecodeWasmString(n), ResolveCompItemRef(item, env, cis));
}

#[k::function(total, internal)]
pub fn EnvRecordCompInstArgAliases(
    args: Term<CompInstantiateArgs>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordCompInstArgAliases;
    erciaa_c: (CompInstantiateArgsSeq::Cons(h, t), env, cis) =>
        EnvRecordCompInstArgAliases(t, EnvRecordSingleCompInstArgAlias(h, env, cis), cis);
    #[k::requires(k::is!(CompInstantiateArg, a))]
    erciaa_1: (a, env, cis) => EnvRecordSingleCompInstArgAlias(a, env, cis);
    #[k::equation(owise)]
    erciaa_o: (_, env, _) => env;
}

#[k::function(total, internal)]
pub fn EnvRecordSingleCompInstArgAlias(
    arg: Term<CompInstantiateArg>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordSingleCompInstArgAlias;
    ersciaa: (CompInstantiateArgSyntax::With(_, item), env, cis) =>
        EnvRecordItemRefAlias(item, ResolveCompItemRef(item, env, cis), env);
}

#[k::function(total, internal)]
pub fn BuildCompInlineExports(
    exps: Term<CompInstanceExports>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
    acc: Term<Map<string::String, CompExternVal>>,
) -> Term<Map<string::String, CompExternVal>>;

k::equations! {
    for BuildCompInlineExports;
    bcie_c: (CompInstanceExportsSeq::Cons(h, t), env, cis, acc) =>
        BuildCompInlineExports(t, env, cis, AddSingleCompInlineExport(h, env, cis, acc));
    #[k::requires(k::is!(CompInstanceExport, e))]
    bcie_1: (e, env, cis, acc) => AddSingleCompInlineExport(e, env, cis, acc);
    #[k::equation(owise)]
    bcie_o: (_, _, _, acc) => acc;
}

#[k::function(total, internal)]
pub fn AddSingleCompInlineExport(
    exp: Term<CompInstanceExport>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
    acc: Term<Map<string::String, CompExternVal>>,
) -> Term<Map<string::String, CompExternVal>>;

k::equations! {
    for AddSingleCompInlineExport;
    ascie_c: (CompInstanceExportSyntax::Export(n, item), env, cis, acc) =>
        map::update(acc, DecodeCompExternName(n), ResolveCompItemRef(item, env, cis));
}

#[k::function(total, internal)]
pub fn EnvRecordCompInlineExportAliases(
    exps: Term<CompInstanceExports>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordCompInlineExportAliases;
    erciea_c: (CompInstanceExportsSeq::Cons(h, t), env, cis) =>
        EnvRecordCompInlineExportAliases(t, EnvRecordSingleCompInlineExportAlias(h, env, cis), cis);
    #[k::requires(k::is!(CompInstanceExport, e))]
    erciea_1: (e, env, cis) => EnvRecordSingleCompInlineExportAlias(e, env, cis);
    #[k::equation(owise)]
    erciea_o: (_, env, _) => env;
}

#[k::function(total, internal)]
pub fn EnvRecordSingleCompInlineExportAlias(
    exp: Term<CompInstanceExport>,
    env: Term<CompEnv>,
    cis: Term<Map<Int, CompInst>>,
) -> Term<CompEnv>;

k::equations! {
    for EnvRecordSingleCompInlineExportAlias;
    ersciea: (CompInstanceExportSyntax::Export(_, item), env, cis) =>
        EnvRecordItemRefAlias(item, ResolveCompItemRef(item, env, cis), env);
}

#[k::function(total, internal)]
pub fn CompInstAddExport(
    ci: Term<CompInst>,
    name: Term<string::String>,
    val: Term<CompExternVal>,
) -> Term<CompInst>;

k::equations! {
    for CompInstAddExport;
    ciae: (CompInstCtor::CompInst(ex, hs, nh, me, ml), name, val) =>
        CompInstCtor::CompInst(map::update(ex, name, val), hs, nh, me, ml);
}

#[k::function(total, internal)]
pub fn CompInstHasExport(ci: Term<CompInst>, name: Term<string::String>) -> Term<Bool>;

k::equations! {
    for CompInstHasExport;
    cihe: (CompInstCtor::CompInst(ex, _, _, _, _), name) => map::in_keys(name, ex);
}

#[k::function(total, internal)]
pub fn CompInstGetExport(ci: Term<CompInst>, name: Term<string::String>) -> Term<CompExternVal>;

k::equations! {
    for CompInstGetExport;
    #[k::requires(map::in_keys(name, ex) && k::is!(CompExternVal, map::get(ex, name)))]
    cige: (CompInstCtor::CompInst(ex, _, _, _, _), name) => map::get(ex, name);
    #[k::equation(owise)]
    cige_miss: (_, _) => CompExternValCtor::CExtType(CompTypeRecCtor::CTOpaque());
}

#[k::function(total, internal)]
pub fn ModInstHasExport(mi: Term<ModInst>, name: Term<string::String>) -> Term<Bool>;

k::equations! {
    for ModInstHasExport;
    mihe: (ModInstCtor::ModInst(_, _, _, _, _, _, _, ex), name) => map::in_keys(name, ex);
}

#[k::function(total, internal)]
pub fn ModInstGetExport(mi: Term<ModInst>, name: Term<string::String>) -> Term<ExternVal>;

k::equations! {
    for ModInstGetExport;
    #[k::requires(map::in_keys(name, ex) && k::is!(ExternVal, map::get(ex, name)))]
    mige: (ModInstCtor::ModInst(_, _, _, _, _, _, _, ex), name) => map::get(ex, name);
    #[k::equation(owise)]
    mige_miss: (_, _) => ExternValCtor::ExtFunc(-1);
}

#[k::function(total, internal)]
pub fn ResolveStartArgs(args: Term<CompStartArgs>, env: Term<CompEnv>) -> Term<CompValList>;

k::equations! {
    for ResolveStartArgs;
    rsa_cons: (CompStartArgsSeq::Cons(h, t), env) =>
        CompValListCtor::Cons(ResolveSingleStartArg(h, env), ResolveStartArgs(t, env));
    #[k::requires(k::is!(CompStartArg, a))]
    rsa_one: (a, env) => CompValListCtor::Cons(ResolveSingleStartArg(a, env), CompValListCtor::Nil());
    #[k::equation(owise)]
    rsa_other: (_, _) => CompValListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResolveSingleStartArg(a: Term<CompStartArg>, env: Term<CompEnv>) -> Term<CompVal>;

k::equations! {
    for ResolveSingleStartArg;
    rssa: (CompStartArgSyntax::Value(idx), env) => EnvGetCompVal(env, idx);
}

#[k::function(total, internal)]
pub fn StartResultNames(rs: Term<CompStartResults>) -> Term<StrList>;

k::equations! {
    for StartResultNames;
    srn_cons: CompStartResultsSeq::Cons(h, t) => StrListCtor::Cons(SingleStartResultName(h), StartResultNames(t));
    #[k::requires(k::is!(CompStartResult, r))]
    srn_one: r => StrListCtor::Cons(SingleStartResultName(r), StrListCtor::Nil());
    #[k::equation(owise)]
    srn_other: _ => StrListCtor::Nil();
}

#[k::function(total, internal)]
pub fn SingleStartResultName(r: Term<CompStartResult>) -> Term<string::String>;

k::equations! {
    for SingleStartResultName;
    ssrn_u: CompStartResultSyntax::Result() => "";
    ssrn_n: CompStartResultSyntax::ResultNamed(id) => IdToString(id);
}

#[k::function(total, internal)]
pub fn BindStartResults(
    names: Term<StrList>,
    vals: Term<CompValList>,
    env: Term<CompEnv>,
) -> Term<CompEnv>;

k::equations! {
    for BindStartResults;
    bsr_step: (StrListCtor::Cons(n, rn), CompValListCtor::Cons(v, rv), env) =>
        BindStartResults(rn, rv, EnvAddCompVal(env, n, v));
    #[k::equation(owise)]
    bsr_done: (_, _, env) => env;
}

#[k::function(total, internal)]
pub fn EnvAddExportedItem(
    env: Term<CompEnv>,
    name: Term<string::String>,
    val: Term<CompExternVal>,
) -> Term<CompEnv>;

k::equations! {
    for EnvAddExportedItem;
    use CompExternValCtor::*;
    eaei_cm: (env, n, CExtCoreMod(m)) => EnvAddCoreMod(env, n, m);
    eaei_f:  (env, n, CExtFunc(a)) => EnvAddCompFunc(env, n, a);
    eaei_v:  (env, n, CExtVal(v)) => EnvAddCompVal(env, n, v);
    eaei_t:  (env, n, CExtType(t)) => EnvAddCompType(env, n, t);
    eaei_i:  (env, n, CExtInst(a)) => EnvAddCompInst(env, n, a);
    eaei_c:  (env, n, CExtComp(fs)) => EnvAddNestedComp(env, n, CompDefRecCtor::Def(fs, OuterCompEnvsCtor::Nil()));
    eaei_ce: (env, n, CExtCompEmpty()) => EnvAddNestedComp(env, n, CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()));
}

#[k::function(total, internal)]
pub fn MaybeSetActiveComp(
    save_active: Term<Bool>,
    cid: Term<Int>,
    prev: Term<RegInst>,
) -> Term<RegInst> {
    if save_active {
        RegInstCtor::RegComp(cid)
    } else {
        prev
    }
}

#[k::function(total, internal)]
pub fn MaybeBindNamedComp(
    save_active: Term<Bool>,
    name: Term<string::String>,
    cid: Term<Int>,
    named: Term<Map<string::String, RegInst>>,
) -> Term<Map<string::String, RegInst>> {
    if save_active && name != "" {
        map::update(named, name, RegInstCtor::RegComp(cid))
    } else {
        named
    }
}

#[k::function(total, internal)]
pub fn IsResourceTypeDef(def: Term<CompTypeDef>) -> Term<Bool>;

k::equations! {
    for IsResourceTypeDef;
    irtd_r:  ResourceTypeDef::Resource(_) => true;
    irtd_rd: ResourceTypeDef::ResourceDtor(_, _) => true;
    #[k::equation(owise)]
    irtd_o:  _ => false;
}

#[k::function(total, internal)]
pub fn ResourceDtorAddr(def: Term<CompTypeDef>, env: Term<CompEnv>) -> Term<Int>;

k::equations! {
    for ResourceDtorAddr;
    rda_d: (ResourceTypeDef::ResourceDtor(_, dtor), env) => EnvGetCoreFunc(env, dtor);
    #[k::equation(owise)]
    rda_n: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn LookupCompImport(
    name: Term<string::String>,
    imports: Term<Map<string::String, CompExternVal>>,
    use_named: Term<Bool>,
    named: Term<Map<string::String, RegInst>>,
) -> Term<Bool> {
    if map::in_keys(name, imports) {
        true
    } else if use_named {
        map::in_keys(name, named)
    } else {
        false
    }
}

#[k::function(total, internal)]
pub fn GetCompImport(
    name: Term<string::String>,
    imports: Term<Map<string::String, CompExternVal>>,
    named: Term<Map<string::String, RegInst>>,
) -> Term<CompExternVal>;

k::equations! {
    for GetCompImport;
    #[k::requires(map::in_keys(name, imports) && k::is!(CompExternVal, map::get(imports, name)))]
    gci_imp: (name, imports, _) => map::get(imports, name);
    #[k::requires(!map::in_keys(name, imports) && map::in_keys(name, named) && k::is!(RegInst, map::get(named, name)))]
    gci_named: (name, imports, named) => RegInstToCompExternVal(map::get(named, name));
    #[k::equation(owise)]
    gci_miss: (_, _, _) => CompExternValCtor::CExtType(CompTypeRecCtor::CTOpaque());
}

#[k::function(total, internal)]
pub fn RegInstToCompExternVal(ri: Term<RegInst>) -> Term<CompExternVal>;

k::equations! {
    for RegInstToCompExternVal;
    ritcev_comp: RegInstCtor::RegComp(cid) => CompExternValCtor::CExtInst(cid);
    #[k::equation(owise)]
    ritcev_none: _ => CompExternValCtor::CExtType(CompTypeRecCtor::CTOpaque());
}

#[k::function(total, internal)]
pub fn ImportDescId(desc: Term<CompExternDesc>) -> Term<string::String>;

k::equations! {
    for ImportDescId;
    use CompExternDescSyntax::*;

    idi_cmt:  CoreModuleTypeNamed(id, _) => IdToString(id);
    idi_cmie: CoreModuleInlineNamedEmpty(id) => IdToString(id);
    idi_cmi:  CoreModuleInlineNamed(id, _) => IdToString(id);
    idi_ft:   FuncTypeNamed(id, _) => IdToString(id);
    idi_fie:  FuncInlineNamedEmpty(id) => IdToString(id);
    idi_fi:   FuncInlineNamed(id, _) => IdToString(id);
    idi_v:    ValueNamed(id, _) => IdToString(id);
    idi_t:    TypeNamed(id, _) => IdToString(id);
    idi_it:   InstanceTypeNamed(id, _) => IdToString(id);
    idi_iie:  InstanceInlineNamedEmpty(id) => IdToString(id);
    idi_ii:   InstanceInlineNamed(id, _) => IdToString(id);
    idi_ct:   ComponentTypeNamed(id, _) => IdToString(id);
    idi_cie:  ComponentInlineNamedEmpty(id) => IdToString(id);
    idi_ci:   ComponentInlineNamed(id, _) => IdToString(id);
    #[k::equation(owise)]
    idi_none: _ => "";
}

#[k::function(total, internal)]
pub fn ImportDescKind(desc: Term<CompExternDesc>) -> Term<Int>;

k::equations! {
    for ImportDescKind;
    use CompExternDescSyntax::*;
    // 0 = core module, 1 = func, 2 = value, 3 = type, 4 = instance, 5 = component
    idk_cm1: CoreModuleType(_) => 0;
    idk_cm2: CoreModuleTypeNamed(_, _) => 0;
    idk_cm3: CoreModuleInlineEmpty() => 0;
    idk_cm4: CoreModuleInlineNamedEmpty(_) => 0;
    idk_cm5: CoreModuleInline(_) => 0;
    idk_cm6: CoreModuleInlineNamed(_, _) => 0;
    idk_f1:  FuncType(_) => 1;
    idk_f2:  FuncTypeNamed(_, _) => 1;
    idk_f3:  FuncInlineEmpty() => 1;
    idk_f4:  FuncInlineNamedEmpty(_) => 1;
    idk_f5:  FuncInline(_) => 1;
    idk_f6:  FuncInlineNamed(_, _) => 1;
    idk_v1:  Value(_) => 2;
    idk_v2:  ValueNamed(_, _) => 2;
    idk_t1:  Type(_) => 3;
    idk_t2:  TypeNamed(_, _) => 3;
    idk_i1:  InstanceType(_) => 4;
    idk_i2:  InstanceTypeNamed(_, _) => 4;
    idk_i3:  InstanceInlineEmpty() => 4;
    idk_i4:  InstanceInlineNamedEmpty(_) => 4;
    idk_i5:  InstanceInline(_) => 4;
    idk_i6:  InstanceInlineNamed(_, _) => 4;
    idk_c1:  ComponentType(_) => 5;
    idk_c2:  ComponentTypeNamed(_, _) => 5;
    idk_c3:  ComponentInlineEmpty() => 5;
    idk_c4:  ComponentInlineNamedEmpty(_) => 5;
    idk_c5:  ComponentInline(_) => 5;
    idk_c6:  ComponentInlineNamed(_, _) => 5;
}

#[k::function(total, internal)]
pub fn IsImportSubResource(desc: Term<CompExternDesc>) -> Term<Bool>;

k::equations! {
    for IsImportSubResource;
    iisr_1: CompExternDescSyntax::Type(ResourceTypeBound::SubResource()) => true;
    iisr_2: CompExternDescSyntax::TypeNamed(_, ResourceTypeBound::SubResource()) => true;
    #[k::equation(owise)]
    iisr_o: _ => false;
}

#[k::function(total, internal)]
pub fn ImportTypeBoundEq(desc: Term<CompExternDesc>, env: Term<CompEnv>) -> Term<CompTypeRec>;

k::equations! {
    for ImportTypeBoundEq;
    itbe_1: (CompExternDescSyntax::Type(TypeBoundEqSyntax::Eq(idx)), env) => EnvGetCompType(env, idx);
    itbe_2: (CompExternDescSyntax::TypeNamed(_, TypeBoundEqSyntax::Eq(idx)), env) => EnvGetCompType(env, idx);
    #[k::equation(owise)]
    itbe_o: (_, _) => CompTypeRecCtor::CTOpaque();
}

#[k::function(total, internal)]
pub fn HasHashSep(name: Term<string::String>) -> Term<Bool> {
    string::find(name, "#", 0) >= 0
}

#[k::function(total, internal)]
pub fn SafeSubstr(
    s: Term<string::String>,
    start: Term<Int>,
    end: Term<Int>,
) -> Term<string::String>;

k::equations! {
    for SafeSubstr;
    #[k::requires(0 <= start && start <= end && end <= string::length(s))]
    ss_ok: (s, start, end) => string::substr(s, start, end);
    #[k::equation(owise)]
    ss_miss: (_, _, _) => "";
}

#[k::function(total, internal)]
pub fn HashPrefix(name: Term<string::String>) -> Term<string::String> {
    SafeSubstr(name, 0, string::find(name, "#", 0))
}

#[k::function(total, internal)]
pub fn HashSuffixAt(name: Term<string::String>, idx: Term<Int>) -> Term<string::String> {
    if idx >= 0 {
        SafeSubstr(name, idx + 1, string::length(name))
    } else {
        ""
    }
}

#[k::function(total, internal)]
pub fn HashSuffix(name: Term<string::String>) -> Term<string::String> {
    HashSuffixAt(name, string::find(name, "#", 0))
}

#[k::function(total, internal)]
pub fn CompInstLookupFuncAddr(ci: Term<CompInst>, name: Term<string::String>) -> Term<Int>;

k::equations! {
    for CompInstLookupFuncAddr;
    cilfa: (CompInstCtor::CompInst(ex, _, _, _, _), name) => LookupCompExternFunc(ex, name);
}

#[k::function(total, internal)]
pub fn LookupCompExternFunc(
    ex: Term<Map<string::String, CompExternVal>>,
    name: Term<string::String>,
) -> Term<Int>;

k::equations! {
    for LookupCompExternFunc;
    #[k::requires(map::in_keys(name, ex) && k::is!(CompExternVal, map::get(ex, name)))]
    lcef_hit: (ex, name) => ExtractCompFuncAddr(map::get(ex, name));
    #[k::equation(owise)]
    lcef_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn CompInstLookupInstAddr(ci: Term<CompInst>, name: Term<string::String>) -> Term<Int>;

k::equations! {
    for CompInstLookupInstAddr;
    cilia: (CompInstCtor::CompInst(ex, _, _, _, _), name) => LookupCompExternInst(ex, name);
}

#[k::function(total, internal)]
pub fn LookupCompExternInst(
    ex: Term<Map<string::String, CompExternVal>>,
    name: Term<string::String>,
) -> Term<Int>;

k::equations! {
    for LookupCompExternInst;
    #[k::requires(map::in_keys(name, ex) && k::is!(CompExternVal, map::get(ex, name)))]
    lcei_hit: (ex, name) => ExtractCompInstAddr(map::get(ex, name));
    #[k::equation(owise)]
    lcei_miss: (_, _) => -1;
}

#[k::function(total, internal)]
pub fn LookupCompIfaceFuncAddr(
    cis: Term<Map<Int, CompInst>>,
    cid: Term<Int>,
    name: Term<string::String>,
) -> Term<Int> {
    if map::in_keys(cid, cis) {
        if k::is!(CompInst, map::get(cis, cid)) {
            if CompInstLookupFuncAddr(map::get(cis, cid), name) >= 0 {
                CompInstLookupFuncAddr(map::get(cis, cid), name)
            } else if HasHashSep(name) {
                LookupSubInstFunc(
                    cis,
                    CompInstLookupInstAddr(map::get(cis, cid), HashPrefix(name)),
                    HashSuffix(name),
                )
            } else {
                -1
            }
        } else {
            -1
        }
    } else {
        -1
    }
}

#[k::function(total, internal)]
pub fn LookupSubInstFunc(
    cis: Term<Map<Int, CompInst>>,
    sub_cid: Term<Int>,
    func_name: Term<string::String>,
) -> Term<Int>;

k::equations! {
    for LookupSubInstFunc;
    #[k::requires(sub_cid >= 0 && map::in_keys(sub_cid, cis) && k::is!(CompInst, map::get(cis, sub_cid)))]
    lsif_hit: (cis, sub_cid, func_name) => CompInstLookupFuncAddr(map::get(cis, sub_cid), func_name);
    #[k::equation(owise)]
    lsif_miss: (_, _, _) => -1;
}

#[k::function(total, internal)]
pub fn SafeModHasExport(
    ms: Term<Map<Int, ModInst>>,
    mid: Term<Int>,
    ename: Term<string::String>,
) -> Term<Bool>;

k::equations! {
    for SafeModHasExport;
    #[k::requires(map::in_keys(mid, ms) && k::is!(ModInst, map::get(ms, mid)))]
    smhe_hit: (ms, mid, ename) => ModInstHasExport(map::get(ms, mid), ename);
    #[k::equation(owise)]
    smhe_miss: (_, _, _) => false;
}

#[k::function(total, internal)]
pub fn SafeCompHasExport(
    cis: Term<Map<Int, CompInst>>,
    cid: Term<Int>,
    ename: Term<string::String>,
) -> Term<Bool>;

k::equations! {
    for SafeCompHasExport;
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    sche_hit: (cis, cid, ename) => CompInstHasExport(map::get(cis, cid), ename);
    #[k::equation(owise)]
    sche_miss: (_, _, _) => false;
}

// ---------------------------------------------------------------------------
// Component Control Markers
// ---------------------------------------------------------------------------

#[k::constructors(sort = ExecControl, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ComponentControl {
    /// Start instantiating a component (`def`, optional `$id`, explicit imports, `use_named`, `save_active`).
    #[k::syntax("#instComp({def}, {name}, {imports}, {use_named}, {save_active})")]
    InstComp {
        def: CompDefRec,
        name: string::String,
        imports: Map<string::String, CompExternVal>,
        use_named: Bool,
        save_active: Bool,
    },
    /// Execute a list of `ComponentFields` sequentially, threading `CompEnv`.
    #[k::syntax("#instCompFields({cid}, {fields}, {env}, {imports}, {use_named})")]
    InstCompFields {
        cid: Int,
        fields: ComponentFields,
        env: CompEnv,
        imports: Map<string::String, CompExternVal>,
        use_named: Bool,
    },
    /// Execute a single `ComponentField`, producing `#compEnvDone(new_env)` on `<k>`.
    #[k::syntax("#instCompField({cid}, {field}, {env}, {imports}, {use_named})")]
    InstCompField {
        cid: Int,
        field: ComponentField,
        env: CompEnv,
        imports: Map<string::String, CompExternVal>,
        use_named: Bool,
    },
    #[k::syntax("#compEnvDone({env})")]
    CompEnvDone { env: CompEnv },
    #[k::syntax("#instCompFieldsNext({cid}, {rest}, {imports}, {use_named})")]
    InstCompFieldsNext {
        cid: Int,
        rest: ComponentFields,
        imports: Map<string::String, CompExternVal>,
        use_named: Bool,
    },
    #[k::syntax("#instCompFinish({cid}, {name}, {save_active})")]
    InstCompFinish {
        cid: Int,
        name: string::String,
        save_active: Bool,
    },
    /// Export the most recently added item of `kind` (`0`=core mod, `1`=func, `3`=type, `4`=inst, `5`=comp)
    /// for inline `(export "name")+` abbreviations on component definitions.
    #[k::syntax("#exportLastCompItem({cid}, {exports}, {kind})")]
    ExportLastCompItem {
        cid: Int,
        exports: CompInlineExports,
        kind: Int,
    },
    /// Evaluate `CoreInstantiateArgs` (supporting inline anonymous `(instance (export ...)+)`).
    #[k::syntax("#evalCoreInstArgs({args}, {env}, {arg_map})")]
    EvalCoreInstArgs {
        args: CoreInstantiateArgs,
        env: CompEnv,
        arg_map: Map<string::String, Int>,
    },
    #[k::syntax("#evalCoreInstArgsNext({rest})")]
    EvalCoreInstArgsNext { rest: CoreInstantiateArgs },
    #[k::syntax("#coreInstArgsDone({arg_map}, {env})")]
    CoreInstArgsDone {
        arg_map: Map<string::String, Int>,
        env: CompEnv,
    },
    #[k::syntax("#finishCoreInstantiate({name}, {norm_mod})")]
    FinishCoreInstantiate {
        name: string::String,
        norm_mod: NormModule,
    },
    /// Dispatch a `canon lift` expression (resolving inline core func / option aliases).
    #[k::syntax("#execCanonLift({cid}, {name}, {func_ty}, {lift}, {env})")]
    ExecCanonLift {
        cid: Int,
        name: string::String,
        func_ty: CompTypeRec,
        lift: CanonLiftExpr,
        env: CompEnv,
    },
    /// Dispatch a `canon lower` expression (resolving inline component func / option aliases).
    #[k::syntax("#execCanonLower({cid}, {name}, {lower}, {env})")]
    ExecCanonLower {
        cid: Int,
        name: string::String,
        lower: CanonLowerExpr,
        env: CompEnv,
    },
    /// Evaluate `CanonOpts` sequentially (supporting inline core export aliases).
    #[k::syntax("#evalCanonOpts({opts}, {acc}, {env})")]
    EvalCanonOpts {
        opts: CanonOpts,
        acc: CanonOptRec,
        env: CompEnv,
    },
    #[k::syntax("#evalCanonOptsNext({rest})")]
    EvalCanonOptsNext { rest: CanonOpts },
    #[k::syntax("#canonOptsDone({opts}, {env})")]
    CanonOptsDone { opts: CanonOptRec, env: CompEnv },
    /// Helper for `canon lift` after decoding `CanonOpts`.
    #[k::syntax("#continueCanonLift({cid}, {name}, {func_ty}, {core_func})")]
    ContinueCanonLift {
        cid: Int,
        name: string::String,
        func_ty: CompTypeRec,
        core_func: Int,
    },
    /// Helper for `canon lower` after decoding `CanonOpts`.
    #[k::syntax("#continueCanonLower({cid}, {name}, {comp_func})")]
    ContinueCanonLower {
        cid: Int,
        name: string::String,
        comp_func: Int,
    },
    /// Helper for `(start ...)` waiting for `CompReturn(vals)`.
    #[k::syntax("#finishCompStart({res_names}, {env})")]
    FinishCompStart { res_names: StrList, env: CompEnv },
    /// Helper for `(alias core export ...)` binding target.
    #[k::syntax("#bindCoreAlias({target}, {val}, {env})")]
    BindCoreAlias {
        target: CoreAliasTarget,
        val: ExternVal,
        env: CompEnv,
    },
    /// Helper for `(alias export ...)` binding target.
    #[k::syntax("#bindCompAlias({target}, {val}, {env})")]
    BindCompAlias {
        target: CompAliasTarget,
        val: CompExternVal,
        env: CompEnv,
    },
    /// Helper for `(alias outer ...)` binding target.
    #[k::syntax("#bindOuterAlias({target}, {src_env}, {idx}, {env})")]
    BindOuterAlias {
        target: OuterAliasTarget,
        src_env: CompEnv,
        idx: Index,
        env: CompEnv,
    },
    /// Collect `CompReturn(vals)` into `<results>` after top-level component `(invoke ...)`.
    #[k::syntax("#collectCompResults")]
    CollectCompResults(),
}

// ---------------------------------------------------------------------------
// Component Instantiation & Invocation Rules
// ---------------------------------------------------------------------------

k::rules! {
    for WasmMachine;
    use CanonAbiControl::*;
    use CanonicalFieldSyntax::*;
    use ComponentControl::*;
    use ComponentFieldSyntax::*;
    use CoreInstControl::*;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;
    use ResourceCanonicalField::*;

    // =======================================================================
    // 1. Top-level `(component ...)` command
    // =======================================================================

    exec_top_comp: {
        k: [c, ..],
        status: Running(),
    } => {
        k: [TopCompToInst(c), ..],
        status: Running(),
    } where c: crate::component::Component;

    // =======================================================================
    // 2. Component Allocation & Field Sequencing
    // =======================================================================

    inst_comp_empty: {
        k: [InstComp(CompDefRecCtor::Empty(_), name, _, _, save_active), ..],
        compinsts: cis,
        activeinst: prev_active,
        script_ids: named,
        nextaddr: cid,
        status: Running(),
    } => {
        k: [..],
        compinsts: map::update(cis, cid, CompInstCtor::CompInst(map::empty(), map::empty(), EmptyPool(), true, true)),
        activeinst: MaybeSetActiveComp(save_active, cid, prev_active),
        script_ids: MaybeBindNamedComp(save_active, name, cid, named),
        nextaddr: cid + 1,
        status: Running(),
    };

    inst_comp_def: {
        k: [InstComp(CompDefRecCtor::Def(fields, outers), name, imports, use_named, save_active), ..],
        compinsts: cis,
        nextaddr: cid,
        status: Running(),
    } => {
        k: [
            InstCompFields(cid, fields, EmptyCompEnv(outers), imports, use_named),
            InstCompFinish(cid, name, save_active),
            ..
        ],
        compinsts: map::update(cis, cid, CompInstCtor::CompInst(map::empty(), map::empty(), EmptyPool(), true, true)),
        nextaddr: cid + 1,
        status: Running(),
    };

    #[k::rule(priority = 45)]
    inst_comp_fields_cons: {
        k: [InstCompFields(cid, ComponentFieldsSeq::Cons(head, tail), env, imports, use_named), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, head, env, imports, use_named),
            InstCompFieldsNext(cid, tail, imports, use_named),
            ..
        ],
        status: Running(),
    };

    inst_comp_fields_single: {
        k: [InstCompFields(cid, f, env, imports, use_named), ..],
        status: Running(),
    } => {
        k: [InstCompField(cid, f, env, imports, use_named), ..],
        status: Running(),
    } where f: ComponentField;

    inst_comp_fields_next: {
        k: [CompEnvDone(env), InstCompFieldsNext(cid, rest, imports, use_named), ..],
        status: Running(),
    } => {
        k: [InstCompFields(cid, rest, env, imports, use_named), ..],
        status: Running(),
    };

    inst_comp_finish: {
        k: [CompEnvDone(_), InstCompFinish(cid, name, save_active), ..],
        activeinst: prev_active,
        script_ids: named,
        status: Running(),
    } => {
        k: [..],
        activeinst: MaybeSetActiveComp(save_active, cid, prev_active),
        script_ids: MaybeBindNamedComp(save_active, name, cid, named),
        status: Running(),
    };

    // =======================================================================
    // 3. Component Fields
    // =======================================================================

    // Custom annotations inside components are ignored at runtime.
    #[k::rule(priority = 40)]
    comp_field_annotation: {
        k: [InstCompField(_, f, env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(env), ..],
        status: Running(),
    } where f: CustomAnnotation;

    // -- Embedded Core Modules --
    comp_field_core_mod_empty: {
        k: [InstCompField(_, CoreModuleEmpty(), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, "", ElaborateModule(MvpModule::Empty()))), ..],
        status: Running(),
    };

    comp_field_core_mod_named_empty: {
        k: [InstCompField(_, CoreModuleNamedEmpty(id), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, IdToString(id), ElaborateModule(MvpModule::Empty()))), ..],
        status: Running(),
    };

    comp_field_core_mod: {
        k: [InstCompField(_, CoreModule(fields), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, "", ElaborateModule(MvpModule::Text(fields)))), ..],
        status: Running(),
    };

    comp_field_core_mod_named: {
        k: [InstCompField(_, CoreModuleNamed(id, fields), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, IdToString(id), ElaborateModule(MvpModule::Text(fields)))), ..],
        status: Running(),
    };

    comp_field_core_mod_export_empty: {
        k: [InstCompField(cid, CoreModuleExportEmpty(exports), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, CoreModuleEmpty(), env, imps, un),
            ExportLastCompItem(cid, exports, 0),
            ..
        ],
        status: Running(),
    };

    comp_field_core_mod_named_export_empty: {
        k: [InstCompField(cid, CoreModuleNamedExportEmpty(id, exports), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, CoreModuleNamedEmpty(id), env, imps, un),
            ExportLastCompItem(cid, exports, 0),
            ..
        ],
        status: Running(),
    };

    comp_field_core_mod_export: {
        k: [InstCompField(cid, CoreModuleExport(exports, fields), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, CoreModule(fields), env, imps, un),
            ExportLastCompItem(cid, exports, 0),
            ..
        ],
        status: Running(),
    };

    comp_field_core_mod_named_export: {
        k: [InstCompField(cid, CoreModuleNamedExport(id, exports, fields), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, CoreModuleNamed(id, fields), env, imps, un),
            ExportLastCompItem(cid, exports, 0),
            ..
        ],
        status: Running(),
    };

    comp_field_core_mod_bin: {
        k: [InstCompField(_, CoreModuleBinary(_), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, "", ElaborateModule(MvpModule::Empty()))), ..],
        status: Running(),
    };

    comp_field_core_mod_bin_named: {
        k: [InstCompField(_, CoreModuleBinaryNamed(id, _), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, IdToString(id), ElaborateModule(MvpModule::Empty()))), ..],
        status: Running(),
    };

    comp_field_core_mod_quote: {
        k: [InstCompField(_, CoreModuleQuote(_), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, "", ElaborateModule(MvpModule::Empty()))), ..],
        status: Running(),
    };

    comp_field_core_mod_quote_named: {
        k: [InstCompField(_, CoreModuleQuoteNamed(id, _), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreMod(env, IdToString(id), ElaborateModule(MvpModule::Empty()))), ..],
        status: Running(),
    };

    // -- Core Types --
    comp_field_core_type: {
        k: [InstCompField(_, CoreType(_), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreType(env, "")), ..],
        status: Running(),
    };

    comp_field_core_type_named: {
        k: [InstCompField(_, CoreTypeNamed(id, _), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreType(env, IdToString(id))), ..],
        status: Running(),
    };

    // -- Core Instances: Instantiate --
    comp_field_core_inst_empty_args: {
        k: [InstCompField(_, CoreInstanceInstantiate(CoreInstantiateExprSyntax::Empty(m)), env, _, _), ..],
        nextaddr: mid,
        status: Running(),
    } => {
        k: [
            InstCoreMod(EnvGetCoreMod(env, m), map::empty(), false, false),
            CompEnvDone(EnvAddCoreInst(env, "", mid)),
            ..
        ],
        nextaddr: mid,
        status: Running(),
    };

    comp_field_core_inst_with_args: {
        k: [InstCompField(_, CoreInstanceInstantiate(CoreInstantiateExprSyntax::WithArgs(m, args)), env, _, _), ..],
        status: Running(),
    } => {
        k: [
            EvalCoreInstArgs(args, env, map::empty()),
            FinishCoreInstantiate("", EnvGetCoreMod(env, m)),
            ..
        ],
        status: Running(),
    };

    comp_field_core_inst_named_empty_args: {
        k: [InstCompField(_, CoreInstanceInstantiateNamed(id, CoreInstantiateExprSyntax::Empty(m)), env, _, _), ..],
        nextaddr: mid,
        status: Running(),
    } => {
        k: [
            InstCoreMod(EnvGetCoreMod(env, m), map::empty(), false, false),
            CompEnvDone(EnvAddCoreInst(env, IdToString(id), mid)),
            ..
        ],
        nextaddr: mid,
        status: Running(),
    };

    comp_field_core_inst_named_with_args: {
        k: [InstCompField(_, CoreInstanceInstantiateNamed(id, CoreInstantiateExprSyntax::WithArgs(m, args)), env, _, _), ..],
        status: Running(),
    } => {
        k: [
            EvalCoreInstArgs(args, env, map::empty()),
            FinishCoreInstantiate(IdToString(id), EnvGetCoreMod(env, m)),
            ..
        ],
        status: Running(),
    };

    #[k::rule(priority = 45)]
    eval_core_inst_args_cons: {
        k: [EvalCoreInstArgs(CoreInstantiateArgsSeq::Cons(h, t), env, arg_map), ..],
        status: Running(),
    } => {
        k: [
            EvalCoreInstArgs(h, env, arg_map),
            EvalCoreInstArgsNext(t),
            ..
        ],
        status: Running(),
    };

    eval_core_inst_args_next: {
        k: [CoreInstArgsDone(arg_map, env), EvalCoreInstArgsNext(rest), ..],
        status: Running(),
    } => {
        k: [EvalCoreInstArgs(rest, env, arg_map), ..],
        status: Running(),
    };

    eval_core_inst_arg_instance: {
        k: [EvalCoreInstArgs(CoreInstantiateArgSyntax::WithInstance(n, i), env, arg_map), ..],
        status: Running(),
    } => {
        k: [CoreInstArgsDone(map::update(arg_map, DecodeWasmString(n), EnvGetCoreInst(env, i)), env), ..],
        status: Running(),
    };

    eval_core_inst_arg_inline_empty: {
        k: [EvalCoreInstArgs(CoreInstantiateArgSyntax::WithInlineEmpty(n), env, arg_map), ..],
        mods: ms,
        nextaddr: mid,
        status: Running(),
    } => {
        k: [CoreInstArgsDone(map::update(arg_map, DecodeWasmString(n), mid), EnvAddCoreInst(env, "", mid)), ..],
        mods: map::update(ms, mid, ModInstCtor::ModInst(map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty())),
        nextaddr: mid + 1,
        status: Running(),
    };

    eval_core_inst_arg_inline_exports: {
        k: [EvalCoreInstArgs(CoreInstantiateArgSyntax::WithInlineExports(n, exps), env, arg_map), ..],
        mods: ms,
        nextaddr: mid,
        status: Running(),
    } => {
        k: [CoreInstArgsDone(map::update(arg_map, DecodeWasmString(n), mid), EnvAddCoreInst(EnvRecordCoreExportAliases(exps, env, ms), "", mid)), ..],
        mods: map::update(ms, mid, ModInstCtor::ModInst(map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), BuildCoreInlineExports(exps, env, ms, map::empty()))),
        nextaddr: mid + 1,
        status: Running(),
    };

    finish_core_instantiate: {
        k: [CoreInstArgsDone(arg_map, env), FinishCoreInstantiate(name, norm_mod), ..],
        nextaddr: mid,
        status: Running(),
    } => {
        k: [
            InstCoreMod(norm_mod, arg_map, false, false),
            CompEnvDone(EnvAddCoreInst(env, name, mid)),
            ..
        ],
        nextaddr: mid,
        status: Running(),
    };

    // -- Core Instances: From Inline Exports --
    comp_field_core_inst_inline_empty: {
        k: [InstCompField(_, CoreInstanceEmpty(), env, _, _), ..],
        mods: ms,
        nextaddr: mid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreInst(env, "", mid)), ..],
        mods: map::update(ms, mid, ModInstCtor::ModInst(map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty())),
        nextaddr: mid + 1,
        status: Running(),
    };

    comp_field_core_inst_inline_named_empty: {
        k: [InstCompField(_, CoreInstanceNamedEmpty(id), env, _, _), ..],
        mods: ms,
        nextaddr: mid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreInst(env, IdToString(id), mid)), ..],
        mods: map::update(ms, mid, ModInstCtor::ModInst(map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty())),
        nextaddr: mid + 1,
        status: Running(),
    };

    comp_field_core_inst_inline: {
        k: [InstCompField(_, CoreInstanceFromExports(exps), env, _, _), ..],
        mods: ms,
        nextaddr: mid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreInst(EnvRecordCoreExportAliases(exps, env, ms), "", mid)), ..],
        mods: map::update(ms, mid, ModInstCtor::ModInst(map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), BuildCoreInlineExports(exps, env, ms, map::empty()))),
        nextaddr: mid + 1,
        status: Running(),
    };

    comp_field_core_inst_inline_named: {
        k: [InstCompField(_, CoreInstanceFromExportsNamed(id, exps), env, _, _), ..],
        mods: ms,
        nextaddr: mid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreInst(EnvRecordCoreExportAliases(exps, env, ms), IdToString(id), mid)), ..],
        mods: map::update(ms, mid, ModInstCtor::ModInst(map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), map::empty(), BuildCoreInlineExports(exps, env, ms, map::empty()))),
        nextaddr: mid + 1,
        status: Running(),
    };

    // -- Nested Components --
    comp_field_nested_empty: {
        k: [InstCompField(_, NestedComponentEmpty(), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddNestedComp(env, "", CompDefRecCtor::Empty(CompEnvPushOuter(env)))), ..],
        status: Running(),
    };

    comp_field_nested_named_empty: {
        k: [InstCompField(_, NestedComponentNamedEmpty(id), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddNestedComp(env, IdToString(id), CompDefRecCtor::Empty(CompEnvPushOuter(env)))), ..],
        status: Running(),
    };

    comp_field_nested: {
        k: [InstCompField(_, NestedComponent(fs), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddNestedComp(env, "", CompDefRecCtor::Def(fs, CompEnvPushOuter(env)))), ..],
        status: Running(),
    };

    comp_field_nested_named: {
        k: [InstCompField(_, NestedComponentNamed(id, fs), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddNestedComp(env, IdToString(id), CompDefRecCtor::Def(fs, CompEnvPushOuter(env)))), ..],
        status: Running(),
    };

    comp_field_nested_bin: {
        k: [InstCompField(_, NestedComponentBinary(_), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddNestedComp(env, "", CompDefRecCtor::Empty(CompEnvPushOuter(env)))), ..],
        status: Running(),
    };

    comp_field_nested_bin_named: {
        k: [InstCompField(_, NestedComponentBinaryNamed(id, _), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddNestedComp(env, IdToString(id), CompDefRecCtor::Empty(CompEnvPushOuter(env)))), ..],
        status: Running(),
    };

    comp_field_nested_export_empty: {
        k: [InstCompField(cid, NestedComponentExportEmpty(exports), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, NestedComponentEmpty(), env, imps, un),
            ExportLastCompItem(cid, exports, 5),
            ..
        ],
        status: Running(),
    };

    comp_field_nested_named_export_empty: {
        k: [InstCompField(cid, NestedComponentNamedExportEmpty(id, exports), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, NestedComponentNamedEmpty(id), env, imps, un),
            ExportLastCompItem(cid, exports, 5),
            ..
        ],
        status: Running(),
    };

    comp_field_nested_export: {
        k: [InstCompField(cid, NestedComponentExport(exports, fs), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, NestedComponent(fs), env, imps, un),
            ExportLastCompItem(cid, exports, 5),
            ..
        ],
        status: Running(),
    };

    comp_field_nested_named_export: {
        k: [InstCompField(cid, NestedComponentNamedExport(id, exports, fs), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, NestedComponentNamed(id, fs), env, imps, un),
            ExportLastCompItem(cid, exports, 5),
            ..
        ],
        status: Running(),
    };

    // -- Component Types (including Resource types!) --
    #[k::requires(IsResourceTypeDef(ty))]
    comp_field_type_resource: {
        k: [InstCompField(cid, Type(ty), env, _, _), ..],
        compresdtors: dtors,
        nextaddr: rid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompType(env, "", CompTypeRecCtor::CTResource(rid))), ..],
        compresdtors: map::update(dtors, rid, ResInfoCtor::ResInfo(cid, ResourceDtorAddr(ty, env))),
        nextaddr: rid + 1,
        status: Running(),
    };

    #[k::requires(!IsResourceTypeDef(ty))]
    comp_field_type_regular: {
        k: [InstCompField(_, Type(ty), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompType(env, "", ResolveCompTypeDef(ty, env))), ..],
        status: Running(),
    };

    #[k::requires(IsResourceTypeDef(ty))]
    comp_field_type_named_resource: {
        k: [InstCompField(cid, TypeNamed(id, ty), env, _, _), ..],
        compresdtors: dtors,
        nextaddr: rid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompType(env, IdToString(id), CompTypeRecCtor::CTResource(rid))), ..],
        compresdtors: map::update(dtors, rid, ResInfoCtor::ResInfo(cid, ResourceDtorAddr(ty, env))),
        nextaddr: rid + 1,
        status: Running(),
    };

    #[k::requires(!IsResourceTypeDef(ty))]
    comp_field_type_named_regular: {
        k: [InstCompField(_, TypeNamed(id, ty), env, _, _), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompType(env, IdToString(id), ResolveCompTypeDef(ty, env))), ..],
        status: Running(),
    };

    comp_field_type_export: {
        k: [InstCompField(cid, TypeExport(exports, ty), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, Type(ty), env, imps, un),
            ExportLastCompItem(cid, exports, 3),
            ..
        ],
        status: Running(),
    };

    comp_field_type_named_export: {
        k: [InstCompField(cid, TypeNamedExport(id, exports, ty), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, TypeNamed(id, ty), env, imps, un),
            ExportLastCompItem(cid, exports, 3),
            ..
        ],
        status: Running(),
    };

    // -- Component Instances: Instantiate --
    comp_field_inst_empty_args: {
        k: [InstCompField(_, InstanceInstantiate(CompInstantiateExprSyntax::Empty(c)), env, _, _), ..],
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [
            InstComp(EnvGetNestedComp(env, c), "", map::empty(), false, false),
            CompEnvDone(EnvAddCompInst(env, "", child_cid)),
            ..
        ],
        nextaddr: child_cid,
        status: Running(),
    };

    comp_field_inst_with_args: {
        k: [InstCompField(_, InstanceInstantiate(CompInstantiateExprSyntax::WithArgs(c, args)), env, _, _), ..],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [
            InstComp(EnvGetNestedComp(env, c), "", BuildCompInstArgMap(args, env, cis, map::empty()), false, false),
            CompEnvDone(EnvAddCompInst(EnvRecordCompInstArgAliases(args, env, cis), "", child_cid)),
            ..
        ],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    };

    comp_field_inst_named_empty_args: {
        k: [InstCompField(_, InstanceInstantiateNamed(id, CompInstantiateExprSyntax::Empty(c)), env, _, _), ..],
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [
            InstComp(EnvGetNestedComp(env, c), "", map::empty(), false, false),
            CompEnvDone(EnvAddCompInst(env, IdToString(id), child_cid)),
            ..
        ],
        nextaddr: child_cid,
        status: Running(),
    };

    comp_field_inst_named_with_args: {
        k: [InstCompField(_, InstanceInstantiateNamed(id, CompInstantiateExprSyntax::WithArgs(c, args)), env, _, _), ..],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [
            InstComp(EnvGetNestedComp(env, c), "", BuildCompInstArgMap(args, env, cis, map::empty()), false, false),
            CompEnvDone(EnvAddCompInst(EnvRecordCompInstArgAliases(args, env, cis), IdToString(id), child_cid)),
            ..
        ],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    };

    comp_field_inst_export: {
        k: [InstCompField(cid, InstanceInstantiateExport(exports, inst), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, InstanceInstantiate(inst), env, imps, un),
            ExportLastCompItem(cid, exports, 4),
            ..
        ],
        status: Running(),
    };

    comp_field_inst_named_export: {
        k: [InstCompField(cid, InstanceInstantiateNamedExport(id, exports, inst), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, InstanceInstantiateNamed(id, inst), env, imps, un),
            ExportLastCompItem(cid, exports, 4),
            ..
        ],
        status: Running(),
    };

    // -- Component Instances: From Inline Exports --
    comp_field_inst_inline_empty: {
        k: [InstCompField(_, InstanceEmpty(), env, _, _), ..],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompInst(env, "", child_cid)), ..],
        compinsts: map::update(cis, child_cid, CompInstCtor::CompInst(map::empty(), map::empty(), EmptyPool(), true, true)),
        nextaddr: child_cid + 1,
        status: Running(),
    };

    comp_field_inst_inline_named_empty: {
        k: [InstCompField(_, InstanceNamedEmpty(id), env, _, _), ..],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompInst(env, IdToString(id), child_cid)), ..],
        compinsts: map::update(cis, child_cid, CompInstCtor::CompInst(map::empty(), map::empty(), EmptyPool(), true, true)),
        nextaddr: child_cid + 1,
        status: Running(),
    };

    comp_field_inst_inline: {
        k: [InstCompField(_, InstanceFromExports(exps), env, _, _), ..],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompInst(EnvRecordCompInlineExportAliases(exps, env, cis), "", child_cid)), ..],
        compinsts: map::update(cis, child_cid, CompInstCtor::CompInst(BuildCompInlineExports(exps, env, cis, map::empty()), map::empty(), EmptyPool(), true, true)),
        nextaddr: child_cid + 1,
        status: Running(),
    };

    comp_field_inst_inline_named: {
        k: [InstCompField(_, InstanceFromExportsNamed(id, exps), env, _, _), ..],
        compinsts: cis,
        nextaddr: child_cid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompInst(EnvRecordCompInlineExportAliases(exps, env, cis), IdToString(id), child_cid)), ..],
        compinsts: map::update(cis, child_cid, CompInstCtor::CompInst(BuildCompInlineExports(exps, env, cis, map::empty()), map::empty(), EmptyPool(), true, true)),
        nextaddr: child_cid + 1,
        status: Running(),
    };

    comp_field_inst_export_empty: {
        k: [InstCompField(cid, InstanceExportEmpty(exports), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, InstanceEmpty(), env, imps, un),
            ExportLastCompItem(cid, exports, 4),
            ..
        ],
        status: Running(),
    };

    comp_field_inst_named_export_empty: {
        k: [InstCompField(cid, InstanceNamedExportEmpty(id, exports), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, InstanceNamedEmpty(id), env, imps, un),
            ExportLastCompItem(cid, exports, 4),
            ..
        ],
        status: Running(),
    };

    comp_field_inst_from_exports_export: {
        k: [InstCompField(cid, InstanceFromExportsExport(exports, items), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, InstanceFromExports(items), env, imps, un),
            ExportLastCompItem(cid, exports, 4),
            ..
        ],
        status: Running(),
    };

    comp_field_inst_from_exports_named_export: {
        k: [InstCompField(cid, InstanceFromExportsNamedExport(id, exports, items), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, InstanceFromExportsNamed(id, items), env, imps, un),
            ExportLastCompItem(cid, exports, 4),
            ..
        ],
        status: Running(),
    };

    // -- Inline `(export "name")+` post-processing on component definitions --
    #[k::rule(priority = 45)]
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    export_last_comp_item_cons: {
        k: [CompEnvDone(env), ExportLastCompItem(cid, CompInlineExportsSeq::Cons(CompInlineExportSyntax::Export(name), rest), kind), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CompEnvDone(EnvAddExportedItem(env, "", EnvGetLastCompItem(env, kind))),
            ExportLastCompItem(cid, rest, kind),
            ..
        ],
        compinsts: map::update(cis, cid, CompInstAddExport(map::get(cis, cid), DecodeCompExternName(name), EnvGetLastCompItem(env, kind))),
        status: Running(),
    };

    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    export_last_comp_item_one: {
        k: [CompEnvDone(env), ExportLastCompItem(cid, CompInlineExportSyntax::Export(name), kind), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddExportedItem(env, "", EnvGetLastCompItem(env, kind))), ..],
        compinsts: map::update(cis, cid, CompInstAddExport(map::get(cis, cid), DecodeCompExternName(name), EnvGetLastCompItem(env, kind))),
        status: Running(),
    };

    // -- Canonical Lift --
    comp_field_lift_type: {
        k: [InstCompField(cid, LiftType(ty, lift), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLift(cid, "", EnvGetCompType(env, ty), lift, env), ..],
        status: Running(),
    };

    comp_field_lift_type_named: {
        k: [InstCompField(cid, LiftTypeNamed(id, ty, lift), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLift(cid, IdToString(id), EnvGetCompType(env, ty), lift, env), ..],
        status: Running(),
    };

    comp_field_lift_inline_empty: {
        k: [InstCompField(cid, LiftInlineEmpty(lift), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLift(cid, "", CompTypeRecCtor::CTFunc(NamedCompTypeListCtor::Nil(), CompTypeListCtor::Nil()), lift, env), ..],
        status: Running(),
    };

    comp_field_lift_inline_named_empty: {
        k: [InstCompField(cid, LiftInlineNamedEmpty(id, lift), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLift(cid, IdToString(id), CompTypeRecCtor::CTFunc(NamedCompTypeListCtor::Nil(), CompTypeListCtor::Nil()), lift, env), ..],
        status: Running(),
    };

    comp_field_lift_inline: {
        k: [InstCompField(cid, LiftInline(sig, lift), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLift(cid, "", ResolveCompFuncSig(sig, env), lift, env), ..],
        status: Running(),
    };

    comp_field_lift_inline_named: {
        k: [InstCompField(cid, LiftInlineNamed(id, sig, lift), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLift(cid, IdToString(id), ResolveCompFuncSig(sig, env), lift, env), ..],
        status: Running(),
    };

    comp_field_lift_type_export: {
        k: [InstCompField(cid, LiftTypeExport(exports, ty, lift), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, LiftType(ty, lift), env, imps, un),
            ExportLastCompItem(cid, exports, 1),
            ..
        ],
        status: Running(),
    };

    comp_field_lift_type_named_export: {
        k: [InstCompField(cid, LiftTypeNamedExport(id, exports, ty, lift), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, LiftTypeNamed(id, ty, lift), env, imps, un),
            ExportLastCompItem(cid, exports, 1),
            ..
        ],
        status: Running(),
    };

    comp_field_lift_inline_empty_export: {
        k: [InstCompField(cid, LiftInlineEmptyExport(exports, lift), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, LiftInlineEmpty(lift), env, imps, un),
            ExportLastCompItem(cid, exports, 1),
            ..
        ],
        status: Running(),
    };

    comp_field_lift_inline_named_empty_export: {
        k: [InstCompField(cid, LiftInlineNamedEmptyExport(id, exports, lift), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, LiftInlineNamedEmpty(id, lift), env, imps, un),
            ExportLastCompItem(cid, exports, 1),
            ..
        ],
        status: Running(),
    };

    comp_field_lift_inline_export: {
        k: [InstCompField(cid, LiftInlineExport(exports, sig, lift), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, LiftInline(sig, lift), env, imps, un),
            ExportLastCompItem(cid, exports, 1),
            ..
        ],
        status: Running(),
    };

    comp_field_lift_inline_named_export: {
        k: [InstCompField(cid, LiftInlineNamedExport(id, exports, sig, lift), env, imps, un), ..],
        status: Running(),
    } => {
        k: [
            InstCompField(cid, LiftInlineNamed(id, sig, lift), env, imps, un),
            ExportLastCompItem(cid, exports, 1),
            ..
        ],
        status: Running(),
    };

    exec_canon_lift_plain_idx: {
        k: [ExecCanonLift(cid, name, fty, CanonLiftExprSyntax::Plain(CoreFuncRefSyntax::Index(cf)), env), ..],
        status: Running(),
    } => {
        k: [
            CanonOptsDone(CanonOptRecCtor::Opts(-1, -1, -1), env),
            ContinueCanonLift(cid, name, fty, EnvGetCoreFunc(env, cf)),
            ..
        ],
        status: Running(),
    };

    exec_canon_lift_opts_idx: {
        k: [ExecCanonLift(cid, name, fty, CanonLiftExprSyntax::WithOpts(CoreFuncRefSyntax::Index(cf), opts), env), ..],
        status: Running(),
    } => {
        k: [
            EvalCanonOpts(opts, CanonOptRecCtor::Opts(-1, -1, -1), env),
            ContinueCanonLift(cid, name, fty, EnvGetCoreFunc(env, cf)),
            ..
        ],
        status: Running(),
    };

    #[k::requires(SafeModHasExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))]
    exec_canon_lift_plain_alias: {
        k: [ExecCanonLift(cid, name, fty, CanonLiftExprSyntax::Plain(CoreFuncRefSyntax::Export(inst, ename)), env), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [
            CanonOptsDone(
                CanonOptRecCtor::Opts(-1, -1, -1),
                EnvAddCoreFunc(env, "", ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ),
            ContinueCanonLift(cid, name, fty, ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ..
        ],
        mods: ms,
        status: Running(),
    };

    #[k::requires(SafeModHasExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))]
    exec_canon_lift_opts_alias: {
        k: [ExecCanonLift(cid, name, fty, CanonLiftExprSyntax::WithOpts(CoreFuncRefSyntax::Export(inst, ename), opts), env), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [
            EvalCanonOpts(
                opts,
                CanonOptRecCtor::Opts(-1, -1, -1),
                EnvAddCoreFunc(env, "", ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ),
            ContinueCanonLift(cid, name, fty, ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ..
        ],
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_canon_lift_alias_missing: {
        k: [ExecCanonLift(_, _, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("core export alias not found"), ..],
        status: Running(),
    };

    continue_canon_lift: {
        k: [CanonOptsDone(opts, env), ContinueCanonLift(cid, name, fty, cf), ..],
        compfuncs: cfs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompFunc(env, name, addr)), ..],
        compfuncs: map::update(cfs, addr, CompFuncInstCtor::CanonLiftFunc(cid, fty, cf, opts)),
        nextaddr: addr + 1,
        status: Running(),
    };

    // -- Canonical Lower --
    comp_field_lower: {
        k: [InstCompField(cid, Lower(lower), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLower(cid, "", lower, env), ..],
        status: Running(),
    };

    comp_field_lower_named: {
        k: [InstCompField(cid, LowerNamed(id, lower), env, _, _), ..],
        status: Running(),
    } => {
        k: [ExecCanonLower(cid, IdToString(id), lower, env), ..],
        status: Running(),
    };

    exec_canon_lower_plain_idx: {
        k: [ExecCanonLower(cid, name, CanonLowerExprSyntax::Plain(CompFuncRefSyntax::Index(f)), env), ..],
        status: Running(),
    } => {
        k: [
            CanonOptsDone(CanonOptRecCtor::Opts(-1, -1, -1), env),
            ContinueCanonLower(cid, name, EnvGetCompFunc(env, f)),
            ..
        ],
        status: Running(),
    };

    exec_canon_lower_opts_idx: {
        k: [ExecCanonLower(cid, name, CanonLowerExprSyntax::WithOpts(CompFuncRefSyntax::Index(f), opts), env), ..],
        status: Running(),
    } => {
        k: [
            EvalCanonOpts(opts, CanonOptRecCtor::Opts(-1, -1, -1), env),
            ContinueCanonLower(cid, name, EnvGetCompFunc(env, f)),
            ..
        ],
        status: Running(),
    };

    #[k::requires(SafeCompHasExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))]
    exec_canon_lower_plain_alias: {
        k: [ExecCanonLower(cid, name, CanonLowerExprSyntax::Plain(CompFuncRefSyntax::Export(inst, ename)), env), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CanonOptsDone(
                CanonOptRecCtor::Opts(-1, -1, -1),
                EnvAddCompFunc(env, "", ExtractCompFuncAddr(LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))),
            ),
            ContinueCanonLower(cid, name, ExtractCompFuncAddr(LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))),
            ..
        ],
        compinsts: cis,
        status: Running(),
    };

    #[k::requires(SafeCompHasExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))]
    exec_canon_lower_opts_alias: {
        k: [ExecCanonLower(cid, name, CanonLowerExprSyntax::WithOpts(CompFuncRefSyntax::Export(inst, ename), opts), env), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            EvalCanonOpts(
                opts,
                CanonOptRecCtor::Opts(-1, -1, -1),
                EnvAddCompFunc(env, "", ExtractCompFuncAddr(LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))),
            ),
            ContinueCanonLower(cid, name, ExtractCompFuncAddr(LookupCompInstExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))),
            ..
        ],
        compinsts: cis,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_canon_lower_plain_alias_stub: {
        k: [ExecCanonLower(cid, name, CanonLowerExprSyntax::Plain(CompFuncRefSyntax::Export(_, ename)), env), ..],
        compfuncs: cfs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            CanonOptsDone(CanonOptRecCtor::Opts(-1, -1, -1), EnvAddCompFunc(env, "", addr)),
            ContinueCanonLower(cid, name, addr),
            ..
        ],
        compfuncs: map::update(cfs, addr, CompFuncInstCtor::UnresolvedCompFunc(DecodeWasmString(ename))),
        nextaddr: addr + 1,
        status: Running(),
    };

    #[k::rule(owise)]
    exec_canon_lower_opts_alias_stub: {
        k: [ExecCanonLower(cid, name, CanonLowerExprSyntax::WithOpts(CompFuncRefSyntax::Export(_, ename), opts), env), ..],
        compfuncs: cfs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [
            EvalCanonOpts(opts, CanonOptRecCtor::Opts(-1, -1, -1), EnvAddCompFunc(env, "", addr)),
            ContinueCanonLower(cid, name, addr),
            ..
        ],
        compfuncs: map::update(cfs, addr, CompFuncInstCtor::UnresolvedCompFunc(DecodeWasmString(ename))),
        nextaddr: addr + 1,
        status: Running(),
    };

    continue_canon_lower: {
        k: [CanonOptsDone(opts, env), ContinueCanonLower(cid, name, cf), ..],
        funcs: fs,
        compfuncs: cfs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, name, addr)), ..],
        funcs: map::update(
            fs,
            addr,
            FuncInstCtor::CanonLowerFunc(
                cid,
                cf,
                opts,
                crate::semantics::canon_abi::SafeCanonLowerCoreFuncType(cfs, cf),
            ),
        ),
        compfuncs: cfs,
        nextaddr: addr + 1,
        status: Running(),
    };

    // -- Canonical ABI Options Evaluation --
    #[k::rule(priority = 45)]
    eval_canon_opts_cons: {
        k: [EvalCanonOpts(CanonOptsSeq::Cons(h, t), acc, env), ..],
        status: Running(),
    } => {
        k: [
            EvalCanonOpts(h, acc, env),
            EvalCanonOptsNext(t),
            ..
        ],
        status: Running(),
    };

    eval_canon_opts_next: {
        k: [CanonOptsDone(acc, env), EvalCanonOptsNext(rest), ..],
        status: Running(),
    } => {
        k: [EvalCanonOpts(rest, acc, env), ..],
        status: Running(),
    };

    eval_canon_opt_utf8: {
        k: [EvalCanonOpts(CanonOptSyntax::Utf8(), acc, env), ..],
        status: Running(),
    } => {
        k: [CanonOptsDone(acc, env), ..],
        status: Running(),
    };

    eval_canon_opt_utf16: {
        k: [EvalCanonOpts(CanonOptSyntax::Utf16(), _, _), ..],
        status: Running(),
    } => {
        k: [Trap("only UTF-8 string encoding is supported"), ..],
        status: Running(),
    };

    eval_canon_opt_latin1: {
        k: [EvalCanonOpts(CanonOptSyntax::Latin1Utf16(), _, _), ..],
        status: Running(),
    } => {
        k: [Trap("only UTF-8 string encoding is supported"), ..],
        status: Running(),
    };

    eval_canon_opt_mem: {
        k: [EvalCanonOpts(CanonOptSyntax::Memory(m), acc, env), ..],
        status: Running(),
    } => {
        k: [CanonOptsDone(CanonOptRecCtor::Opts(EnvGetCoreMem(env, m), OptsReallocAddr(acc), OptsPostReturnAddr(acc)), env), ..],
        status: Running(),
    };

    #[k::requires(SafeModHasExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))]
    eval_canon_opt_mem_alias: {
        k: [EvalCanonOpts(CanonOptSyntax::MemoryAlias(inst, ename), acc, env), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [
            CanonOptsDone(
                CanonOptRecCtor::Opts(
                    ExtractCoreMemAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename))),
                    OptsReallocAddr(acc),
                    OptsPostReturnAddr(acc),
                ),
                EnvAddCoreMem(env, "", ExtractCoreMemAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ),
            ..
        ],
        mods: ms,
        status: Running(),
    };

    eval_canon_opt_realloc: {
        k: [EvalCanonOpts(CanonOptSyntax::Realloc(f), acc, env), ..],
        status: Running(),
    } => {
        k: [CanonOptsDone(CanonOptRecCtor::Opts(OptsMemAddr(acc), EnvGetCoreFunc(env, f), OptsPostReturnAddr(acc)), env), ..],
        status: Running(),
    };

    #[k::requires(SafeModHasExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))]
    eval_canon_opt_realloc_alias: {
        k: [EvalCanonOpts(CanonOptSyntax::ReallocAlias(inst, ename), acc, env), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [
            CanonOptsDone(
                CanonOptRecCtor::Opts(
                    OptsMemAddr(acc),
                    ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename))),
                    OptsPostReturnAddr(acc),
                ),
                EnvAddCoreFunc(env, "", ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ),
            ..
        ],
        mods: ms,
        status: Running(),
    };

    eval_canon_opt_post_return: {
        k: [EvalCanonOpts(CanonOptSyntax::PostReturn(f), acc, env), ..],
        status: Running(),
    } => {
        k: [CanonOptsDone(CanonOptRecCtor::Opts(OptsMemAddr(acc), OptsReallocAddr(acc), EnvGetCoreFunc(env, f)), env), ..],
        status: Running(),
    };

    #[k::requires(SafeModHasExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))]
    eval_canon_opt_post_return_alias: {
        k: [EvalCanonOpts(CanonOptSyntax::PostReturnAlias(inst, ename), acc, env), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [
            CanonOptsDone(
                CanonOptRecCtor::Opts(
                    OptsMemAddr(acc),
                    OptsReallocAddr(acc),
                    ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename))),
                ),
                EnvAddCoreFunc(env, "", ExtractCoreFuncAddr(LookupModInstExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))),
            ),
            ..
        ],
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    eval_canon_opt_alias_missing: {
        k: [EvalCanonOpts(_, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("core export alias not found"), ..],
        status: Running(),
    };

    // -- Resource Canonical Intrinsics --
    comp_field_res_new: {
        k: [InstCompField(cid, ResourceNew(r), env, _, _), ..],
        funcs: fs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, "", addr)), ..],
        funcs: map::update(fs, addr, FuncInstCtor::CanonResourceNew(cid, ExtractResourceId(EnvGetCompType(env, r)))),
        nextaddr: addr + 1,
        status: Running(),
    };

    comp_field_res_new_named: {
        k: [InstCompField(cid, ResourceNewNamed(id, r), env, _, _), ..],
        funcs: fs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, IdToString(id), addr)), ..],
        funcs: map::update(fs, addr, FuncInstCtor::CanonResourceNew(cid, ExtractResourceId(EnvGetCompType(env, r)))),
        nextaddr: addr + 1,
        status: Running(),
    };

    comp_field_res_drop: {
        k: [InstCompField(cid, ResourceDrop(r), env, _, _), ..],
        funcs: fs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, "", addr)), ..],
        funcs: map::update(fs, addr, FuncInstCtor::CanonResourceDrop(cid, ExtractResourceId(EnvGetCompType(env, r)))),
        nextaddr: addr + 1,
        status: Running(),
    };

    comp_field_res_drop_named: {
        k: [InstCompField(cid, ResourceDropNamed(id, r), env, _, _), ..],
        funcs: fs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, IdToString(id), addr)), ..],
        funcs: map::update(fs, addr, FuncInstCtor::CanonResourceDrop(cid, ExtractResourceId(EnvGetCompType(env, r)))),
        nextaddr: addr + 1,
        status: Running(),
    };

    comp_field_res_rep: {
        k: [InstCompField(cid, ResourceRep(r), env, _, _), ..],
        funcs: fs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, "", addr)), ..],
        funcs: map::update(fs, addr, FuncInstCtor::CanonResourceRep(cid, ExtractResourceId(EnvGetCompType(env, r)))),
        nextaddr: addr + 1,
        status: Running(),
    };

    comp_field_res_rep_named: {
        k: [InstCompField(cid, ResourceRepNamed(id, r), env, _, _), ..],
        funcs: fs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCoreFunc(env, IdToString(id), addr)), ..],
        funcs: map::update(fs, addr, FuncInstCtor::CanonResourceRep(cid, ExtractResourceId(EnvGetCompType(env, r)))),
        nextaddr: addr + 1,
        status: Running(),
    };

    // -- Aliases --
    #[k::requires(SafeModHasExport(ms, EnvGetCoreInst(env, inst), DecodeWasmString(ename)))]
    comp_field_alias_core_export: {
        k: [InstCompField(_, CompAliasSyntax::CoreExport(inst, ename, target), env, _, _), ..],
        mods: ms,
        status: Running(),
    } => {
        k: [BindCoreAlias(target, ModInstGetExport(map::get(ms, EnvGetCoreInst(env, inst)), DecodeWasmString(ename)), env), ..],
        mods: ms,
        status: Running(),
    };

    #[k::rule(owise)]
    comp_field_alias_core_export_missing: {
        k: [InstCompField(_, CompAliasSyntax::CoreExport(_, _, _), _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("core export alias not found"), ..],
        status: Running(),
    };

    bind_core_alias_f: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::Func(), ExternValCtor::ExtFunc(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreFunc(env, "", a)), ..], status: Running(), };

    bind_core_alias_fn: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::FuncNamed(id), ExternValCtor::ExtFunc(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreFunc(env, IdToString(id), a)), ..], status: Running(), };

    bind_core_alias_t: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::Table(), ExternValCtor::ExtTable(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreTable(env, "", a)), ..], status: Running(), };

    bind_core_alias_tn: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::TableNamed(id), ExternValCtor::ExtTable(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreTable(env, IdToString(id), a)), ..], status: Running(), };

    bind_core_alias_m: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::Memory(), ExternValCtor::ExtMem(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreMem(env, "", a)), ..], status: Running(), };

    bind_core_alias_mn: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::MemoryNamed(id), ExternValCtor::ExtMem(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreMem(env, IdToString(id), a)), ..], status: Running(), };

    bind_core_alias_g: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::Global(), ExternValCtor::ExtGlobal(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreGlobal(env, "", a)), ..], status: Running(), };

    bind_core_alias_gn: {
        k: [BindCoreAlias(CoreAliasTargetSyntax::GlobalNamed(id), ExternValCtor::ExtGlobal(a), env), ..],
        status: Running(),
    } => { k: [CompEnvDone(EnvAddCoreGlobal(env, IdToString(id), a)), ..], status: Running(), };

    // Component export alias
    #[k::requires(SafeCompHasExport(cis, EnvGetCompInst(env, inst), DecodeWasmString(ename)))]
    comp_field_alias_comp_export: {
        k: [InstCompField(_, CompAliasSyntax::Export(inst, ename, target), env, _, _), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [BindCompAlias(target, CompInstGetExport(map::get(cis, EnvGetCompInst(env, inst)), DecodeWasmString(ename)), env), ..],
        compinsts: cis,
        status: Running(),
    };

    // Unresolved component export alias (e.g. from stubbed host import instance): bind lazy stub!
    #[k::rule(owise)]
    comp_field_alias_comp_export_stub: {
        k: [InstCompField(_, CompAliasSyntax::Export(_, ename, target), env, _, _), ..],
        compfuncs: cfs,
        compinsts: cis,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(BindStubCompAlias(target, DecodeWasmString(ename), addr, env)), ..],
        compfuncs: map::update(cfs, addr, CompFuncInstCtor::UnresolvedCompFunc(DecodeWasmString(ename))),
        compinsts: map::update(cis, addr, CompInstCtor::CompInst(map::empty(), map::empty(), EmptyPool(), true, true)),
        nextaddr: addr + 1,
        status: Running(),
    };

    bind_comp_alias_cm:  { k: [BindCompAlias(CompAliasTargetSyntax::CoreModule(), CompExternValCtor::CExtCoreMod(m), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCoreMod(env, "", m)), ..], status: Running(), };
    bind_comp_alias_cmn: { k: [BindCompAlias(CompAliasTargetSyntax::CoreModuleNamed(id), CompExternValCtor::CExtCoreMod(m), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCoreMod(env, IdToString(id), m)), ..], status: Running(), };
    bind_comp_alias_f:   { k: [BindCompAlias(CompAliasTargetSyntax::Func(), CompExternValCtor::CExtFunc(a), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompFunc(env, "", a)), ..], status: Running(), };
    bind_comp_alias_fn:  { k: [BindCompAlias(CompAliasTargetSyntax::FuncNamed(id), CompExternValCtor::CExtFunc(a), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompFunc(env, IdToString(id), a)), ..], status: Running(), };
    bind_comp_alias_v:   { k: [BindCompAlias(CompAliasTargetSyntax::Value(), CompExternValCtor::CExtVal(v), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompVal(env, "", v)), ..], status: Running(), };
    bind_comp_alias_vn:  { k: [BindCompAlias(CompAliasTargetSyntax::ValueNamed(id), CompExternValCtor::CExtVal(v), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompVal(env, IdToString(id), v)), ..], status: Running(), };
    bind_comp_alias_t:   { k: [BindCompAlias(CompAliasTargetSyntax::Type(), CompExternValCtor::CExtType(t), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompType(env, "", t)), ..], status: Running(), };
    bind_comp_alias_tn:  { k: [BindCompAlias(CompAliasTargetSyntax::TypeNamed(id), CompExternValCtor::CExtType(t), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompType(env, IdToString(id), t)), ..], status: Running(), };
    bind_comp_alias_i:   { k: [BindCompAlias(CompAliasTargetSyntax::Instance(), CompExternValCtor::CExtInst(a), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompInst(env, "", a)), ..], status: Running(), };
    bind_comp_alias_in:  { k: [BindCompAlias(CompAliasTargetSyntax::InstanceNamed(id), CompExternValCtor::CExtInst(a), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompInst(env, IdToString(id), a)), ..], status: Running(), };
    bind_comp_alias_c:   { k: [BindCompAlias(CompAliasTargetSyntax::Component(), CompExternValCtor::CExtComp(fs), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddNestedComp(env, "", CompDefRecCtor::Def(fs, OuterCompEnvsCtor::Nil()))), ..], status: Running(), };
    bind_comp_alias_cn:  { k: [BindCompAlias(CompAliasTargetSyntax::ComponentNamed(id), CompExternValCtor::CExtComp(fs), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddNestedComp(env, IdToString(id), CompDefRecCtor::Def(fs, OuterCompEnvsCtor::Nil()))), ..], status: Running(), };
    bind_comp_alias_ce:  { k: [BindCompAlias(CompAliasTargetSyntax::Component(), CompExternValCtor::CExtCompEmpty(), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddNestedComp(env, "", CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()))), ..], status: Running(), };
    bind_comp_alias_cen: { k: [BindCompAlias(CompAliasTargetSyntax::ComponentNamed(id), CompExternValCtor::CExtCompEmpty(), env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddNestedComp(env, IdToString(id), CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()))), ..], status: Running(), };

    // Outer alias
    comp_field_alias_outer: {
        k: [InstCompField(_, CompAliasSyntax::Outer(count, idx, target), env, _, _), ..],
        status: Running(),
    } => {
        k: [BindOuterAlias(target, WalkOuterEnv(env, OuterCountToInt(count)), idx, env), ..],
        status: Running(),
    };

    bind_outer_cm:  { k: [BindOuterAlias(OuterAliasTargetSyntax::CoreModule(), src, idx, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCoreMod(env, "", EnvGetCoreMod(src, idx))), ..], status: Running(), };
    bind_outer_cmn: { k: [BindOuterAlias(OuterAliasTargetSyntax::CoreModuleNamed(id), src, idx, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCoreMod(env, IdToString(id), EnvGetCoreMod(src, idx))), ..], status: Running(), };
    bind_outer_ct:  { k: [BindOuterAlias(OuterAliasTargetSyntax::CoreType(), _, _, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCoreType(env, "")), ..], status: Running(), };
    bind_outer_ctn: { k: [BindOuterAlias(OuterAliasTargetSyntax::CoreTypeNamed(id), _, _, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCoreType(env, IdToString(id))), ..], status: Running(), };
    bind_outer_t:   { k: [BindOuterAlias(OuterAliasTargetSyntax::Type(), src, idx, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompType(env, "", EnvGetCompType(src, idx))), ..], status: Running(), };
    bind_outer_tn:  { k: [BindOuterAlias(OuterAliasTargetSyntax::TypeNamed(id), src, idx, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddCompType(env, IdToString(id), EnvGetCompType(src, idx))), ..], status: Running(), };
    bind_outer_c:   { k: [BindOuterAlias(OuterAliasTargetSyntax::Component(), src, idx, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddNestedComp(env, "", EnvGetNestedComp(src, idx))), ..], status: Running(), };
    bind_outer_cn:  { k: [BindOuterAlias(OuterAliasTargetSyntax::ComponentNamed(id), src, idx, env), ..], status: Running(), } => { k: [CompEnvDone(EnvAddNestedComp(env, IdToString(id), EnvGetNestedComp(src, idx))), ..], status: Running(), };

    // -- Component Imports --
    #[k::requires(LookupCompImport(DecodeCompExternName(name), imports, use_named, named))]
    comp_field_import_resolved: {
        k: [InstCompField(_, Import(name, desc), env, imports, use_named), ..],
        namedinsts: named,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddExportedItem(env, ImportDescId(desc), GetCompImport(DecodeCompExternName(name), imports, named))), ..],
        namedinsts: named,
        status: Running(),
    };

    #[k::requires(!LookupCompImport(DecodeCompExternName(name), imports, use_named, named))]
    missing_component_import: {
        k: [InstCompField(_, Import(name, _), _, imports, use_named), ..],
        allow_stubs: false, namedinsts: named, status: Running(),
    } => {
        k: [Trap("missing component import"), ..],
    };

    // Explicit syntax fixtures can instantiate with lazy host stubs.
    #[k::requires(!LookupCompImport(DecodeCompExternName(name), imports, use_named, named) && IsImportSubResource(desc))]
    comp_field_import_stub_resource: {
        allow_stubs: true,
        k: [InstCompField(_, Import(name, desc), env, imports, use_named), ..],
        compresdtors: dtors,
        namedinsts: named,
        nextaddr: rid,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddCompType(env, ImportDescId(desc), CompTypeRecCtor::CTResource(rid))), ..],
        compresdtors: map::update(dtors, rid, ResInfoCtor::ResInfo(-1, -1)),
        namedinsts: named,
        nextaddr: rid + 1,
        status: Running(),
    };

    #[k::rule(owise)]
    comp_field_import_stub: {
        allow_stubs: true,
        k: [InstCompField(_, Import(name, desc), env, _, _), ..],
        compinsts: cis,
        compfuncs: cfs,
        nextaddr: addr,
        status: Running(),
    } => {
        k: [CompEnvDone(BindStubImport(desc, DecodeCompExternName(name), addr, env)), ..],
        compinsts: map::update(cis, addr, CompInstCtor::CompInst(map::empty(), map::empty(), EmptyPool(), true, true)),
        compfuncs: map::update(cfs, addr, CompFuncInstCtor::UnresolvedCompFunc(DecodeCompExternName(name))),
        nextaddr: addr + 1,
        status: Running(),
    };

    // -- Component Exports --
    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    comp_field_export: {
        k: [InstCompField(cid, ComponentFieldSyntax::Export(name, item), env, _, _), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddExportedItem(EnvRecordItemRefAlias(item, ResolveCompItemRef(item, env, cis), env), "", ResolveCompItemRef(item, env, cis))), ..],
        compinsts: map::update(cis, cid, CompInstAddExport(map::get(cis, cid), DecodeCompExternName(name), ResolveCompItemRef(item, env, cis))),
        status: Running(),
    };

    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    comp_field_export_named: {
        k: [InstCompField(cid, ExportNamed(id, name, item), env, _, _), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddExportedItem(EnvRecordItemRefAlias(item, ResolveCompItemRef(item, env, cis), env), IdToString(id), ResolveCompItemRef(item, env, cis))), ..],
        compinsts: map::update(cis, cid, CompInstAddExport(map::get(cis, cid), DecodeCompExternName(name), ResolveCompItemRef(item, env, cis))),
        status: Running(),
    };

    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    comp_field_export_ascribed: {
        k: [InstCompField(cid, ExportAscribed(name, item, _), env, _, _), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddExportedItem(EnvRecordItemRefAlias(item, ResolveCompItemRef(item, env, cis), env), "", ResolveCompItemRef(item, env, cis))), ..],
        compinsts: map::update(cis, cid, CompInstAddExport(map::get(cis, cid), DecodeCompExternName(name), ResolveCompItemRef(item, env, cis))),
        status: Running(),
    };

    #[k::requires(map::in_keys(cid, cis) && k::is!(CompInst, map::get(cis, cid)))]
    comp_field_export_ascribed_named: {
        k: [InstCompField(cid, ExportAscribedNamed(id, name, item, _), env, _, _), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [CompEnvDone(EnvAddExportedItem(EnvRecordItemRefAlias(item, ResolveCompItemRef(item, env, cis), env), IdToString(id), ResolveCompItemRef(item, env, cis))), ..],
        compinsts: map::update(cis, cid, CompInstAddExport(map::get(cis, cid), DecodeCompExternName(name), ResolveCompItemRef(item, env, cis))),
        status: Running(),
    };

    // -- Component Start --
    comp_field_start_empty: {
        k: [InstCompField(_, StartEmpty(f), env, _, _), ..],
        status: Running(),
    } => {
        k: [
            CallCompFunc(EnvGetCompFunc(env, f), CompValListCtor::Nil()),
            FinishCompStart(StrListCtor::Nil(), env),
            ..
        ],
        status: Running(),
    };

    #[k::rule(priority = 45)]
    comp_field_start_both: {
        k: [InstCompField(_, Start(f, CompStartTailSyntax::Both(args, res)), env, _, _), ..],
        status: Running(),
    } => {
        k: [
            CallCompFunc(EnvGetCompFunc(env, f), ResolveStartArgs(args, env)),
            FinishCompStart(StartResultNames(res), env),
            ..
        ],
        status: Running(),
    };

    comp_field_start_args: {
        k: [InstCompField(_, Start(f, args), env, _, _), ..],
        status: Running(),
    } => {
        k: [
            CallCompFunc(EnvGetCompFunc(env, f), ResolveStartArgs(args, env)),
            FinishCompStart(StrListCtor::Nil(), env),
            ..
        ],
        status: Running(),
    } where args: CompStartArgs;

    comp_field_start_res: {
        k: [InstCompField(_, Start(f, res), env, _, _), ..],
        status: Running(),
    } => {
        k: [
            CallCompFunc(EnvGetCompFunc(env, f), CompValListCtor::Nil()),
            FinishCompStart(StartResultNames(res), env),
            ..
        ],
        status: Running(),
    } where res: CompStartResults;

    finish_comp_start: {
        k: [CompReturn(vals), FinishCompStart(res_names, env), ..],
        status: Running(),
    } => {
        k: [CompEnvDone(BindStartResults(res_names, vals, env)), ..],
        status: Running(),
    };

    // =======================================================================
    // 4. Component-Level WAST `(invoke ...)`
    // =======================================================================

    // Direct exported component function OR `"pkg:ns/iface#func"` interface function
    #[k::requires(LookupCompIfaceFuncAddr(cis, cid, name) >= 0)]
    invoke_comp_func: {
        k: [InvokeInst(RegInstCtor::RegComp(cid), name, args), ..],
        compinsts: cis,
        status: Running(),
    } => {
        k: [
            CallCompFunc(LookupCompIfaceFuncAddr(cis, cid, name), ResultsToCompValList(args)),
            CollectCompResults(),
            ..
        ],
        compinsts: cis,
        status: Running(),
    };

    #[k::rule(owise)]
    invoke_comp_missing: {
        k: [InvokeInst(RegInstCtor::RegComp(_), _, _), ..],
        status: Running(),
    } => {
        k: [..],
        status: Trapped("component export not found"),
    };

    collect_comp_results: {
        k: [CompReturn(vals), CollectCompResults(), ..],
        results: prev,
        status: Running(),
    } => {
        k: [..],
        results: AppendResultList(prev, CompValListToResults(vals)),
        status: Running(),
    };
}

// ---------------------------------------------------------------------------
// Small Stub & Extraction Helpers
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn TopCompToInst(c: Term<crate::component::Component>) -> Term<ExecControl>;

k::equations! {
    for TopCompToInst;
    use ComponentControl::*;
    use ComponentSyntax::*;

    tcti_empty:       Empty() => InstComp(CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()), "", map::empty(), true, true);
    tcti_empty_named: EmptyNamed(id) => InstComp(CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()), IdToString(id), map::empty(), true, true);
    tcti_text:        Text(fields) => InstComp(CompDefRecCtor::Def(fields, OuterCompEnvsCtor::Nil()), "", map::empty(), true, true);
    tcti_text_named:  TextNamed(id, fields) => InstComp(CompDefRecCtor::Def(fields, OuterCompEnvsCtor::Nil()), IdToString(id), map::empty(), true, true);
    tcti_bin:         Binary(_) => InstComp(CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()), "", map::empty(), true, true);
    tcti_bin_named:   BinaryNamed(id, _) => InstComp(CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()), IdToString(id), map::empty(), true, true);
    tcti_quote:       Quote(_) => InstComp(CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()), "", map::empty(), true, true);
    tcti_quote_named: QuoteNamed(id, _) => InstComp(CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()), IdToString(id), map::empty(), true, true);
}

#[k::function(total, internal)]
pub fn ExtractCompFuncAddr(v: Term<CompExternVal>) -> Term<Int>;

k::equations! {
    for ExtractCompFuncAddr;
    ecfa_f: CompExternValCtor::CExtFunc(a) => a;
    #[k::equation(owise)]
    ecfa_o: _ => -1;
}

#[k::function(total, internal)]
pub fn ExtractCompInstAddr(v: Term<CompExternVal>) -> Term<Int>;

k::equations! {
    for ExtractCompInstAddr;
    ecia_i: CompExternValCtor::CExtInst(a) => a;
    #[k::equation(owise)]
    ecia_o: _ => -1;
}

#[k::function(total, internal)]
pub fn BindStubImport(
    desc: Term<CompExternDesc>,
    name: Term<string::String>,
    addr: Term<Int>,
    env: Term<CompEnv>,
) -> Term<CompEnv> {
    if ImportDescKind(desc) == 0 {
        EnvAddCoreMod(env, ImportDescId(desc), ElaborateModule(MvpModule::Empty()))
    } else if ImportDescKind(desc) == 1 {
        EnvAddCompFunc(env, ImportDescId(desc), addr)
    } else if ImportDescKind(desc) == 2 {
        EnvAddCompVal(env, ImportDescId(desc), CompValCtor::CVU32(0))
    } else if ImportDescKind(desc) == 3 {
        EnvAddCompType(env, ImportDescId(desc), ImportTypeBoundEq(desc, env))
    } else if ImportDescKind(desc) == 4 {
        EnvAddCompInst(env, ImportDescId(desc), addr)
    } else {
        EnvAddNestedComp(
            env,
            ImportDescId(desc),
            CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()),
        )
    }
}

#[k::function(total, internal)]
pub fn BindStubCompAlias(
    target: Term<CompAliasTarget>,
    _name: Term<string::String>,
    addr: Term<Int>,
    env: Term<CompEnv>,
) -> Term<CompEnv>;

k::equations! {
    for BindStubCompAlias;
    use CompAliasTargetSyntax::*;

    bsca_cm:  (CoreModule(), _, _, env) => EnvAddCoreMod(env, "", ElaborateModule(MvpModule::Empty()));
    bsca_cmn: (CoreModuleNamed(id), _, _, env) => EnvAddCoreMod(env, IdToString(id), ElaborateModule(MvpModule::Empty()));
    bsca_f:   (Func(), _, addr, env) => EnvAddCompFunc(env, "", addr);
    bsca_fn:  (FuncNamed(id), _, addr, env) => EnvAddCompFunc(env, IdToString(id), addr);
    bsca_v:   (Value(), _, _, env) => EnvAddCompVal(env, "", CompValCtor::CVU32(0));
    bsca_vn:  (ValueNamed(id), _, _, env) => EnvAddCompVal(env, IdToString(id), CompValCtor::CVU32(0));
    bsca_t:   (Type(), _, _, env) => EnvAddCompType(env, "", CompTypeRecCtor::CTOpaque());
    bsca_tn:  (TypeNamed(id), _, _, env) => EnvAddCompType(env, IdToString(id), CompTypeRecCtor::CTOpaque());
    bsca_i:   (Instance(), _, addr, env) => EnvAddCompInst(env, "", addr);
    bsca_in:  (InstanceNamed(id), _, addr, env) => EnvAddCompInst(env, IdToString(id), addr);
    bsca_c:   (Component(), _, _, env) => EnvAddNestedComp(env, "", CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()));
    bsca_cn:  (ComponentNamed(id), _, _, env) => EnvAddNestedComp(env, IdToString(id), CompDefRecCtor::Empty(OuterCompEnvsCtor::Nil()));
}
