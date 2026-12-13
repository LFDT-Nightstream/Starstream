//! Operational execution semantics for `wasm-krs`:
//!
//! - [`tokens`]: decoding WAT numeric/identifier/string tokens into K `Int`/`String`/`Bytes`.
//! - [`elaborate`]: unfolding folded WAT, resolving `$id` binders to numeric
//!   indices, and expanding inline abbreviations into normalized Core Wasm IR.
//! - [`core`]: Core Wasm instantiation and execution (MVP + `mutable-global` +
//!   `multi-value` + `sign-extension-ops` + `reference-types` + `bulk-memory` +
//!   `tail-call`; integer/reference/memory fragment without `f32`/`f64`).
//! - [`component`]: Component Model instantiation, linking, aliases, and
//!   component-level invocation.
//! - [`canon_abi`]: synchronous MVP + UTF-8 + Resources Canonical ABI
//!   (direct port of `WebAssembly/component-model/design/mvp/canonical-abi/definitions.py`).

pub mod canon_abi;
pub mod component;
pub mod core;
pub mod elaborate;
pub mod tokens;

use k::Term;
use k::builtin::{Bool, Bytes, Int, KSequence, Map, bytes, int, map, string};

use crate::WasmDocument;
use crate::core::reference_types::RefTypesHeapType;
use crate::script::{
    CompScriptVal, CompScriptValSyntax, InvokeActionSyntax, ScriptCmdSyntax, ScriptRecordField,
    ScriptRecordFieldSyntax, ScriptRecordFields, ScriptRecordFieldsSeq, ScriptVal, ScriptValSyntax,
    ScriptVals, ScriptValsSeq, WasmDocumentSeq,
};
use crate::semantics::elaborate::{NormFuncType, NormInstrs, NormModule};
use crate::semantics::tokens::{
    DecodeIntVal, DecodeNat, DecodeWasmChar, DecodeWasmString, IdToString,
};

// ---------------------------------------------------------------------------
// Shared internal runtime sorts
// ---------------------------------------------------------------------------

k::sorts! {
    // Core Wasm runtime value (`i32`, `i64`, `funcref`, `externref`).
    Val: k::KResult;
    // Core Wasm operand stack (cons-list, head = top of stack).
    ValStack: k::KResult;
    // Ordered list of Core Wasm values (for elements, arguments, results).
    ValList: k::KResult;
    // Ordered list of strings (for flags, names, label stacks).
    StrList: k::KResult;
    // Ordered list of integers (for `br_table` targets, addresses).
    IntList: k::KResult;
    // Stack of active Canonical ABI lowered-call lender frames (per-call lent handles).
    LendStack: k::KResult;

    // Component Model runtime value (UTF-8 + MVP compound types + resources).
    CompVal: k::KResult;
    // Optional Component Model value (for `variant` payloads and `result` ok/err).
    OptCompVal: k::KResult;
    // Ordered list of Component Model values.
    CompValList: k::KResult;
    // Single `(field_name, val)` entry inside a `CVRecord`.
    CompFieldVal: k::KResult;
    // Ordered list of record field values.
    CompFieldValList: k::KResult;

    // Resolved Component Model type (internal representation for Canonical ABI).
    CompTypeRec: k::KResult;
    // Optional resolved Component Model type.
    OptCompTypeRec: k::KResult;
    // List of resolved Component Model types.
    CompTypeList: k::KResult;
    // Named field/case/param entry in a resolved component type.
    NamedCompType: k::KResult;
    NamedCompTypeList: k::KResult;
    NamedOptCompType: k::KResult;
    NamedOptCompTypeList: k::KResult;
    // Canonical ABI options bundle (`memory`, `realloc`, `post_return`, `utf8`).
    CanonOptRec: k::KResult;

    // Core store items.
    FuncInst: k::KResult;
    TableInst: k::KResult;
    MemInst: k::KResult;
    GlobalInst: k::KResult;
    ElemInst: k::KResult;
    DataInst: k::KResult;
    ExternVal: k::KResult;
    ModInst: k::KResult;

    // Component store items.
    CompExternVal: k::KResult;
    HandleEntry: k::KResult;
    ResInfo: k::KResult;
    CompInst: k::KResult;
    HandlePool: k::KResult;
    CompFuncInst: k::KResult;

    // Registered or active instance handle (core module or component).
    RegInst: k::KResult;

    // Invocation output item / list (for `<results>` and `assert_return`).
    ResultItem: k::KResult;
    ResultList: k::KResult;

    // Top-level execution status (`Running`, `Done`, `Trapped`).
    ExecStatus: k::KResult;

    // Internal control/script markers placed on `<k>`.
    ExecControl: k::KItem;
    // Trap boundary markers (`#scriptDone`, `#trapHandler`) that stop `#trap` unwinding.
    TrapStop: k::KItem;
}

// ---------------------------------------------------------------------------
// Core & Component value constructors
// ---------------------------------------------------------------------------

#[k::constructors(sort = Val, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ValCtor {
    #[k::syntax("#i32({v})")] ValI32 { v: Int },
    #[k::syntax("#i64({v})")] ValI64 { v: Int },
    #[k::syntax("#funcref({addr})")] ValFuncRef { addr: Int },
    #[k::syntax("#externref({addr})")] ValExternRef { addr: Int },
}

#[k::constructors(sort = ValStack, result = k::KResult, internal)]
#[k::cons_list]
#[k::precedence((Empty, Cons))]
#[rustfmt::skip]
pub enum ValStackCtor {
    #[k::syntax(".ValStack")] Empty(),
    #[k::syntax("{head} : {tail}")] Cons { head: Val, tail: ValStack },
}

#[k::constructors(sort = ValList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum ValListCtor {
    #[k::syntax(".ValList")] Nil(),
    #[k::syntax("#vcons({head}, {tail})")] Cons { head: Val, tail: ValList },
}

#[k::constructors(sort = StrList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum StrListCtor {
    #[k::syntax(".StrList")] Nil(),
    #[k::syntax("#scons({head}, {tail})")] Cons { head: string::String, tail: StrList },
}

#[k::constructors(sort = IntList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum IntListCtor {
    #[k::syntax(".IntList")] Nil(),
    #[k::syntax("#icons({head}, {tail})")] Cons { head: Int, tail: IntList },
}

#[k::constructors(sort = LendStack, result = k::KResult, internal)]
#[k::precedence((Empty, Push))]
#[rustfmt::skip]
pub enum LendStackCtor {
    #[k::syntax(".LendStack")] Empty(),
    #[k::syntax("#lendFrame({comp_id}, {handles}, {tail})")]
    Push { comp_id: Int, handles: IntList, tail: LendStack },
}

#[k::constructors(sort = OptCompVal, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum OptCompValCtor {
    #[k::syntax("#cvNone")] OptNone(),
    #[k::syntax("#cvSome({val})")] OptSome { val: CompVal },
}

#[k::constructors(sort = CompValList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum CompValListCtor {
    #[k::syntax(".CompValList")] Nil(),
    #[k::syntax("#cvcons({head}, {tail})")] Cons { head: CompVal, tail: CompValList },
}

#[k::constructors(sort = CompFieldVal, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompFieldValCtor {
    #[k::syntax("#cfield({name}, {val})")] Field { name: string::String, val: CompVal },
}

#[k::constructors(sort = CompFieldValList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum CompFieldValListCtor {
    #[k::syntax(".CompFieldValList")] Nil(),
    #[k::syntax("#cfcons({head}, {tail})")] Cons { head: CompFieldVal, tail: CompFieldValList },
}

#[k::constructors(sort = CompVal, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompValCtor {
    #[k::syntax("#cvBool({v})")] CVBool { v: Bool },
    #[k::syntax("#cvS8({v})")] CVS8 { v: Int },
    #[k::syntax("#cvU8({v})")] CVU8 { v: Int },
    #[k::syntax("#cvS16({v})")] CVS16 { v: Int },
    #[k::syntax("#cvU16({v})")] CVU16 { v: Int },
    #[k::syntax("#cvS32({v})")] CVS32 { v: Int },
    #[k::syntax("#cvU32({v})")] CVU32 { v: Int },
    #[k::syntax("#cvS64({v})")] CVS64 { v: Int },
    #[k::syntax("#cvU64({v})")] CVU64 { v: Int },
    #[k::syntax("#cvChar({v})")] CVChar { v: Int },
    #[k::syntax("#cvString({v})")] CVString { v: Bytes },
    #[k::syntax("#cvRecord({fields})")] CVRecord { fields: CompFieldValList },
    #[k::syntax("#cvVariant({case}, {payload})")] CVVariant { case: string::String, payload: OptCompVal },
    #[k::syntax("#cvList({elems})")] CVList { elems: CompValList },
    #[k::syntax("#cvTuple({elems})")] CVTuple { elems: CompValList },
    #[k::syntax("#cvFlags({names})")] CVFlags { names: StrList },
    #[k::syntax("#cvEnum({case})")] CVEnum { case: string::String },
    #[k::syntax("#cvOptionNone")] CVOptionNone(),
    #[k::syntax("#cvOptionSome({val})")] CVOptionSome { val: CompVal },
    #[k::syntax("#cvResultOk({val})")] CVResultOk { val: OptCompVal },
    #[k::syntax("#cvResultErr({val})")] CVResultErr { val: OptCompVal },
    #[k::syntax("#cvOwn({handle})")] CVOwn { handle: Int },
    #[k::syntax("#cvBorrow({handle})")] CVBorrow { handle: Int },
}

// ---------------------------------------------------------------------------
// Resolved Component Model types & canonical options
// ---------------------------------------------------------------------------

#[k::constructors(sort = OptCompTypeRec, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum OptCompTypeRecCtor {
    #[k::syntax("#ctNone")] None(),
    #[k::syntax("#ctSome({ty})")] Some { ty: CompTypeRec },
}

#[k::constructors(sort = CompTypeList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum CompTypeListCtor {
    #[k::syntax(".CompTypeList")] Nil(),
    #[k::syntax("#ctcons({head}, {tail})")] Cons { head: CompTypeRec, tail: CompTypeList },
}

#[k::constructors(sort = NamedCompType, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NamedCompTypeCtor {
    #[k::syntax("#nct({name}, {ty})")] Entry { name: string::String, ty: CompTypeRec },
}

#[k::constructors(sort = NamedCompTypeList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NamedCompTypeListCtor {
    #[k::syntax(".NamedCompTypeList")] Nil(),
    #[k::syntax("#nctcons({head}, {tail})")] Cons { head: NamedCompType, tail: NamedCompTypeList },
}

#[k::constructors(sort = NamedOptCompType, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum NamedOptCompTypeCtor {
    #[k::syntax("#noct({name}, {ty})")] Entry { name: string::String, ty: OptCompTypeRec },
}

#[k::constructors(sort = NamedOptCompTypeList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum NamedOptCompTypeListCtor {
    #[k::syntax(".NamedOptCompTypeList")] Nil(),
    #[k::syntax("#noctcons({head}, {tail})")] Cons { head: NamedOptCompType, tail: NamedOptCompTypeList },
}

#[k::constructors(sort = CompTypeRec, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompTypeRecCtor {
    #[k::syntax("#ctBool")] CTBool(),
    #[k::syntax("#ctS8")] CTS8(),
    #[k::syntax("#ctU8")] CTU8(),
    #[k::syntax("#ctS16")] CTS16(),
    #[k::syntax("#ctU16")] CTU16(),
    #[k::syntax("#ctS32")] CTS32(),
    #[k::syntax("#ctU32")] CTU32(),
    #[k::syntax("#ctS64")] CTS64(),
    #[k::syntax("#ctU64")] CTU64(),
    #[k::syntax("#ctChar")] CTChar(),
    #[k::syntax("#ctString")] CTString(),
    #[k::syntax("#ctRecord({fields})")] CTRecord { fields: NamedCompTypeList },
    #[k::syntax("#ctVariant({cases})")] CTVariant { cases: NamedOptCompTypeList },
    #[k::syntax("#ctList({elem})")] CTList { elem: CompTypeRec },
    #[k::syntax("#ctTuple({elems})")] CTTuple { elems: CompTypeList },
    #[k::syntax("#ctFlags({names})")] CTFlags { names: StrList },
    #[k::syntax("#ctEnum({names})")] CTEnum { names: StrList },
    #[k::syntax("#ctOption({inner})")] CTOption { inner: CompTypeRec },
    #[k::syntax("#ctResult({ok}, {err})")] CTResult { ok: OptCompTypeRec, err: OptCompTypeRec },
    #[k::syntax("#ctOwn({res_id})")] CTOwn { res_id: Int },
    #[k::syntax("#ctBorrow({res_id})")] CTBorrow { res_id: Int },
    #[k::syntax("#ctResource({res_id})")] CTResource { res_id: Int },
    #[k::syntax("#ctFunc({params}, {results})")] CTFunc {
        params: NamedCompTypeList,
        results: CompTypeList,
    },
    #[k::syntax("#ctOpaque")] CTOpaque(),
}

#[k::constructors(sort = CanonOptRec, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CanonOptRecCtor {
    /// `mem_addr`, `realloc_addr`, `post_return_addr` are `-1` when omitted.
    #[k::syntax("#canonOpts({mem_addr}, {realloc_addr}, {post_return_addr})")]
    Opts {
        mem_addr: Int,
        realloc_addr: Int,
        post_return_addr: Int,
    },
}

// ---------------------------------------------------------------------------
// Store items (Core Wasm + Component Model)
// ---------------------------------------------------------------------------

#[k::constructors(sort = FuncInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum FuncInstCtor {
    #[k::syntax("#wasmFunc({mod_id}, {func_ty}, {local_defaults}, {body})")]
    WasmFunc {
        mod_id: Int,
        func_ty: NormFuncType,
        local_defaults: ValList,
        body: NormInstrs,
    },
    /// Unresolved external import stub: traps when invoked.
    #[k::syntax("#unresolvedFunc({module}, {name}, {func_ty})")]
    UnresolvedFunc {
        module: string::String,
        name: string::String,
        func_ty: NormFuncType,
    },
    /// Core function created by `canon lower`.
    #[k::syntax("#canonLowerFunc({comp_id}, {target_comp_func}, {opts}, {func_ty})")]
    CanonLowerFunc {
        comp_id: Int,
        target_comp_func: Int,
        opts: CanonOptRec,
        func_ty: NormFuncType,
    },
    /// Core functions created by `canon resource.{new,drop,rep}`.
    #[k::syntax("#canonResourceNew({comp_id}, {res_id})")]
    CanonResourceNew { comp_id: Int, res_id: Int },
    #[k::syntax("#canonResourceDrop({comp_id}, {res_id})")]
    CanonResourceDrop { comp_id: Int, res_id: Int },
    #[k::syntax("#canonResourceRep({comp_id}, {res_id})")]
    CanonResourceRep { comp_id: Int, res_id: Int },
}

#[k::constructors(sort = TableInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum TableInstCtor {
    #[k::syntax("#tableInst({max}, {size}, {null_val}, {elems})")]
    TableInst {
        max: Int,
        size: Int,
        null_val: Val,
        elems: Map<Int, Val>,
    },
}

#[k::constructors(sort = MemInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum MemInstCtor {
    #[k::syntax("#memInst({max}, {pages}, {data})")]
    MemInst {
        max: Int,
        pages: Int,
        data: Bytes,
    },
}

#[k::constructors(sort = GlobalInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum GlobalInstCtor {
    #[k::syntax("#globalInst({mutable}, {val})")]
    GlobalInst { mutable: Bool, val: Val },
}

#[k::constructors(sort = ElemInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ElemInstCtor {
    #[k::syntax("#elemInst({elems}, {dropped})")]
    ElemInst { elems: ValList, dropped: Bool },
}

#[k::constructors(sort = DataInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum DataInstCtor {
    #[k::syntax("#dataInst({data}, {dropped})")]
    DataInst { data: Bytes, dropped: Bool },
}

#[k::constructors(sort = ExternVal, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ExternValCtor {
    #[k::syntax("#extFunc({addr})")] ExtFunc { addr: Int },
    #[k::syntax("#extTable({addr})")] ExtTable { addr: Int },
    #[k::syntax("#extMem({addr})")] ExtMem { addr: Int },
    #[k::syntax("#extGlobal({addr})")] ExtGlobal { addr: Int },
}

#[k::constructors(sort = ModInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ModInstCtor {
    #[k::syntax("#modInst({types}, {funcs}, {tables}, {mems}, {globals}, {elems}, {datas}, {exports})")]
    ModInst {
        types: Map<Int, NormFuncType>,
        funcs: Map<Int, Int>,
        tables: Map<Int, Int>,
        mems: Map<Int, Int>,
        globals: Map<Int, Int>,
        elems: Map<Int, Int>,
        datas: Map<Int, Int>,
        exports: Map<string::String, ExternVal>,
    },
}

#[k::constructors(sort = CompExternVal, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompExternValCtor {
    #[k::syntax("#cExtCoreMod({module})")] CExtCoreMod { module: NormModule },
    #[k::syntax("#cExtFunc({addr})")] CExtFunc { addr: Int },
    #[k::syntax("#cExtVal({val})")] CExtVal { val: CompVal },
    #[k::syntax("#cExtType({ty})")] CExtType { ty: CompTypeRec },
    #[k::syntax("#cExtInst({addr})")] CExtInst { addr: Int },
    #[k::syntax("#cExtComp({fields})")] CExtComp { fields: crate::component::ComponentFields },
    #[k::syntax("#cExtCompEmpty")] CExtCompEmpty(),
}

#[k::constructors(sort = HandleEntry, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum HandleEntryCtor {
    #[k::syntax("#handleEntry({rep}, {is_own}, {lend_count}, {res_id})")]
    HandleEntry {
        rep: Int,
        is_own: Bool,
        lend_count: Int,
        res_id: Int,
    },
}

#[k::constructors(sort = ResInfo, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ResInfoCtor {
    /// Resource type metadata: owning component instance ID (`-1` if imported/abstract)
    /// and destructor core function store address (`-1` if none).
    #[k::syntax("#resInfo({owner_comp}, {dtor_addr})")]
    ResInfo { owner_comp: Int, dtor_addr: Int },
}

/// Wasmtime 51 keeps a per-instance stack of vacant slots. Borrowed slots
/// count separately from outstanding lends on an owned slot.
#[k::constructors(sort = HandlePool, result = k::KResult, internal)]
pub enum Pool {
    #[k::syntax("#handlePool({fresh}, {free}, {borrowed})")]
    Slots {
        fresh: Int,
        free: IntList,
        borrowed: Int,
    },
}

#[k::function(total, internal)]
pub fn EmptyPool() -> Term<HandlePool> {
    Pool::Slots(1, IntListCtor::Nil(), 0)
}

#[k::constructors(sort = CompInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompInstCtor {
    #[k::syntax("#compInst({exports}, {handles}, {next_handle}, {may_enter}, {may_leave})")]
    CompInst {
        exports: Map<string::String, CompExternVal>,
        handles: Map<Int, HandleEntry>,
        next_handle: HandlePool,
        may_enter: Bool,
        may_leave: Bool,
    },
}

#[k::constructors(sort = CompFuncInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum CompFuncInstCtor {
    #[k::syntax("#canonLiftFunc({comp_id}, {func_ty}, {core_func}, {opts})")]
    CanonLiftFunc {
        comp_id: Int,
        func_ty: CompTypeRec,
        core_func: Int,
        opts: CanonOptRec,
    },
    #[k::syntax("#unresolvedCompFunc({name})")]
    UnresolvedCompFunc { name: string::String },
}

#[k::constructors(sort = RegInst, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum RegInstCtor {
    #[k::syntax("#regNone")] RegNone(),
    #[k::syntax("#regCore({addr})")] RegCore { addr: Int },
    #[k::syntax("#regComp({addr})")] RegComp { addr: Int },
}

#[k::constructors(sort = ResultItem, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ResultItemCtor {
    #[k::syntax("#coreRes({val})")] CoreRes { val: Val },
    #[k::syntax("#coreAnyFuncRef")] CoreAnyFuncRef(),
    #[k::syntax("#coreAnyExternRef")] CoreAnyExternRef(),
    #[k::syntax("#compRes({val})")] CompRes { val: CompVal },
}

#[k::constructors(sort = ResultList, result = k::KResult, internal)]
#[k::precedence((Nil, Cons))]
#[rustfmt::skip]
pub enum ResultListCtor {
    #[k::syntax(".ResultList")] Nil(),
    #[k::syntax("#rcons({head}, {tail})")] Cons { head: ResultItem, tail: ResultList },
}

#[k::constructors(sort = ExecStatus, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ExecStatusCtor {
    #[k::syntax("#running")] Running(),
    #[k::syntax("#done")] Done(),
    #[k::syntax("#trapped({msg})")] Trapped { msg: string::String },
}

#[k::constructors(sort = TrapStop, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum TrapStopCtor {
    /// Marks the end of a top-level WAST script.
    #[k::syntax("#scriptDone")] ScriptDone(),
    /// Catches a `#trap(_)` for `(assert_trap ...)`, unwinding the call/value stack
    /// while preserving store & component-instance state (so trapped components remain
    /// poisoned with `may_enter = false`, per the Canonical ABI spec).
    #[k::syntax("#trapHandler({saved_stack}, {saved_locals}, {saved_mod}, {saved_results})")]
    TrapHandler {
        saved_stack: ValStack,
        saved_locals: Map<Int, Val>,
        saved_mod: Int,
        saved_results: ResultList,
    },
    /// Releases per-call resource lends when unwinding past a `canon lower` scope.
    #[k::syntax("#lendScope({comp_id})")]
    LendScope { comp_id: Int },
}

#[k::constructors(sort = ExecControl, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ExecControlCtor {
    /// Unwinds the continuation to a `TrapHandler` or top-level `Trapped` state.
    #[k::syntax("#trap({msg})")] Trap { msg: string::String },
    /// Structured block/loop/if label boundary on `<k>`.
    /// `br_arity` is the number of values carried by `br` (`p` for `loop`, `r` for `block`/`if`);
    /// `end_arity` is the number of values kept on normal fallthrough (`r`).
    #[k::syntax("#label({br_arity}, {end_arity}, {cont}, {saved_stack})")]
    Label {
        br_arity: Int,
        end_arity: Int,
        cont: NormInstrs,
        saved_stack: ValStack,
    },
    /// Function call frame boundary on `<k>`.
    #[k::syntax("#frame({arity}, {saved_locals}, {saved_mod}, {saved_stack})")]
    Frame {
        arity: Int,
        saved_locals: Map<Int, Val>,
        saved_mod: Int,
        saved_stack: ValStack,
    },
    /// Internal branch unwinding token (`br depth`).
    #[k::syntax("#br({depth})")] Br { depth: Int },
    /// Internal return unwinding token.
    #[k::syntax("#return")] Return(),
    /// Internal tail-call unwinding token: unwinds to enclosing `Frame`, then enters `func_addr`.
    #[k::syntax("#tailCall({func_addr}, {args})")]
    TailCall { func_addr: Int, args: ValList },
    /// Captures top `arity` core values into `<results>` after a top-level `(invoke ...)`.
    #[k::syntax("#collectCoreResults({arity}, {saved_stack})")]
    CollectCoreResults { arity: Int, saved_stack: ValStack },
    /// Checks `<results>` against expected `ResultList` for `(assert_return ...)`.
    #[k::syntax("#checkAssertReturn({expected}, {saved_results})")]
    CheckAssertReturn {
        expected: ResultList,
        saved_results: ResultList,
    },
    /// Invokes an already-resolved instance export (`RegInst`, export name, evaluated `ResultList` args).
    #[k::syntax("#invokeInst({inst}, {name}, {args})")]
    InvokeInst {
        inst: RegInst,
        name: string::String,
        args: ResultList,
    },
    /// Invokes a core function by store address with already-pushed or explicit `ValList` args.
    #[k::syntax("#callCoreAddr({addr})")]
    CallCoreAddr { addr: Int },
    /// Saves top of `valstack` into a global address during module instantiation.
    #[k::syntax("#finishGlobalInit({addr}, {saved_stack})")]
    FinishGlobalInit { addr: Int, saved_stack: ValStack },
    /// Saves top of `valstack` (`i32` offset) and copies active data bytes into memory.
    #[k::syntax("#finishDataActive({mem_idx}, {data_bytes}, {saved_stack})")]
    FinishDataActive {
        mem_idx: Int,
        data_bytes: Bytes,
        saved_stack: ValStack,
    },
    /// Saves top of `valstack` (`i32` offset) and copies active elem values into table.
    #[k::syntax("#finishElemActive({table_idx}, {elems}, {saved_stack})")]
    FinishElemActive {
        table_idx: Int,
        elems: ValList,
        saved_stack: ValStack,
    },
    /// Evaluates each elem item expression and collects into a `ValList` before storing.
    #[k::syntax("#evalElemItems({items}, {acc}, {dest})")]
    EvalElemItems {
        items: crate::semantics::elaborate::NormInstrList,
        acc: ValList,
        dest: ElemDest,
    },
    #[k::syntax("#finishElemItem({rest}, {acc}, {dest}, {saved_stack})")]
    FinishElemItem {
        rest: crate::semantics::elaborate::NormInstrList,
        acc: ValList,
        dest: ElemDest,
        saved_stack: ValStack,
    },
    /// Records the result of a component function call into `<results>` (or forwards to a caller).
    #[k::syntax("#compReturn({vals})")]
    CompReturn { vals: CompValList },
}

k::sorts! {
    // Destination for evaluated element expressions (`passive`, `active`, or `declarative`).
    ElemDest: k::KResult;
}

#[k::constructors(sort = ElemDest, result = k::KResult, internal)]
#[rustfmt::skip]
pub enum ElemDestCtor {
    #[k::syntax("#elemDestPassive({addr})")] Passive { addr: Int },
    #[k::syntax("#elemDestActive({addr}, {table_idx}, {offset_expr})")]
    Active {
        addr: Int,
        table_idx: Int,
        offset_expr: NormInstrs,
    },
}

// ---------------------------------------------------------------------------
// Machine Configuration & End Predicates
// ---------------------------------------------------------------------------

/// Full execution configuration for Core WebAssembly + Component Model + WAST scripts.
#[k::configuration]
pub struct WasmMachine {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub valstack: ValStack,
    #[k::cell]
    pub locals: Map<Int, Val>,
    #[k::cell]
    pub curmod: Int,
    #[k::cell]
    pub funcs: Map<Int, FuncInst>,
    #[k::cell]
    pub tables: Map<Int, TableInst>,
    #[k::cell]
    pub mems: Map<Int, MemInst>,
    #[k::cell]
    pub globals: Map<Int, GlobalInst>,
    #[k::cell]
    pub elems: Map<Int, ElemInst>,
    #[k::cell]
    pub datas: Map<Int, DataInst>,
    #[k::cell]
    pub mods: Map<Int, ModInst>,
    #[k::cell]
    pub compinsts: Map<Int, CompInst>,
    #[k::cell]
    pub compfuncs: Map<Int, CompFuncInst>,
    #[k::cell]
    pub compresdtors: Map<Int, ResInfo>,
    #[k::cell]
    pub lenders: LendStack,
    #[k::cell]
    pub namedinsts: Map<string::String, RegInst>,
    // WAST $ids are private to the script. Only register publishes an import.
    #[k::cell(name = "scriptIds")]
    pub script_ids: Map<string::String, RegInst>,
    #[k::cell]
    pub activeinst: RegInst,
    #[k::cell]
    pub nextaddr: Int,
    #[k::cell]
    pub results: ResultList,
    #[k::cell]
    pub status: ExecStatus,
    #[k::cell(name = "allowStubs")]
    pub allow_stubs: Bool,
}

impl WasmMachine {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: WasmDocument,
        #[k::config_var(name = "ALLOW_STUBS", default = false)] allow_stubs: Bool,
    ) -> Self {
        Self {
            allow_stubs,
            k: k::k![pgm, TrapStopCtor::ScriptDone()],
            valstack: ValStackCtor::Empty(),
            locals: map::empty(),
            curmod: -1,
            funcs: map::empty(),
            tables: map::empty(),
            mems: map::empty(),
            globals: map::empty(),
            elems: map::empty(),
            datas: map::empty(),
            mods: map::empty(),
            compinsts: map::empty(),
            compfuncs: map::empty(),
            compresdtors: map::empty(),
            lenders: LendStackCtor::Empty(),
            namedinsts: map::empty(),
            script_ids: map::empty(),
            activeinst: RegInstCtor::RegNone(),
            nextaddr: 0,
            results: ResultListCtor::Nil(),
            status: ExecStatusCtor::Running(),
        }
    }
}

/// Normal completion: computation queue drained and status is `#done`.
#[k::end(finished)]
pub fn finished(
    k::cells! {
        status: k::configuration::Cell(ExecStatusCtor::Done()),
        ..
    }: WasmMachine,
) {
}

/// Uncaught runtime trap (e.g. division by zero, out-of-bounds memory, failed assertion).
#[k::end(refused)]
pub fn trapped(
    msg: string::String,
    k::cells! {
        status: k::configuration::Cell(ExecStatusCtor::Trapped(msg)),
        ..
    }: WasmMachine,
) -> k::Term<string::String> {
    msg
}

// ---------------------------------------------------------------------------
// Shared helper functions on value lists / stacks / integer normalization
// ---------------------------------------------------------------------------

#[k::constant]
pub const POW32: Int = 0x1_0000_0000;

#[k::constant]
pub const POW31: Int = 0x8000_0000;

#[k::constant]
pub const POW64: Int = 0x1_0000_0000_0000_0000;

#[k::constant]
pub const POW63: Int = 0x8000_0000_0000_0000;

#[k::constant]
pub const PAGE_SIZE: Int = 65536;

#[k::function(total, internal)]
pub fn Chop32(v: Term<Int>) -> Term<Int> {
    int::rem_euclid(v, POW32)
}

#[k::function(total, internal)]
pub fn Chop64(v: Term<Int>) -> Term<Int> {
    int::rem_euclid(v, POW64)
}

#[k::function(total, internal)]
pub fn Signed32(v: Term<Int>) -> Term<Int> {
    if Chop32(v) >= POW31 {
        Chop32(v) - POW32
    } else {
        Chop32(v)
    }
}

#[k::function(total, internal)]
pub fn Signed64(v: Term<Int>) -> Term<Int> {
    if Chop64(v) >= POW63 {
        Chop64(v) - POW64
    } else {
        Chop64(v)
    }
}

#[k::function(total, internal)]
pub fn BoolToI32(b: Term<Bool>) -> Term<Int> {
    if b { 1 } else { 0 }
}

/// Pop top `n` values from `stack` in call order (bottom-to-top, so `arg0` is first).
#[k::function(total, internal)]
pub fn TakeStackVals(n: Term<Int>, stack: Term<ValStack>, acc: Term<ValList>) -> Term<ValList>;

k::equations! {
    for TakeStackVals;

    #[k::requires(n <= 0)]
    take_zero: (n, _, acc) => acc;

    #[k::requires(n > 0)]
    take_step: (n, ValStackCtor::Cons(v, rest), acc) => TakeStackVals(n - 1, rest, ValListCtor::Cons(v, acc));

    #[k::equation(owise)]
    take_empty: (_, _, acc) => acc;
}

/// Drop top `n` values from `stack`.
#[k::function(total, internal)]
pub fn DropStackVals(n: Term<Int>, stack: Term<ValStack>) -> Term<ValStack>;

k::equations! {
    for DropStackVals;
    use ValStackCtor::*;

    #[k::requires(n <= 0)]
    drop_zero: (n, s) => s;

    #[k::requires(n > 0)]
    drop_step: (n, Cons(_, rest)) => DropStackVals(n - 1, rest);

    #[k::equation(owise)]
    drop_empty: (_, s) => s;
}

/// Push a `ValList` (in order `v0, v1, ...`) onto a `ValStack` (so last element ends up on top).
#[k::function(total, internal)]
pub fn PushValList(vals: Term<ValList>, stack: Term<ValStack>) -> Term<ValStack>;

k::equations! {
    for PushValList;
    use ValListCtor::*;

    push_vl_nil:  (Nil(), s) => s;
    push_vl_cons: (Cons(v, rest), s) => PushValList(rest, ValStackCtor::Cons(v, s));
}

#[k::function(total, internal)]
pub fn AppendValList(a: Term<ValList>, b: Term<ValList>) -> Term<ValList>;

k::equations! {
    for AppendValList;
    use ValListCtor::*;

    append_vl_nil:  (Nil(), b) => b;
    append_vl_cons: (Cons(h, t), b) => Cons(h, AppendValList(t, b));
}

#[k::function(total, internal)]
pub fn ValListLen(vs: Term<ValList>) -> Term<Int>;

k::equations! {
    for ValListLen;
    use ValListCtor::*;

    vl_len_nil:  Nil() => 0;
    vl_len_cons: Cons(_, t) => 1 + ValListLen(t);
}

#[k::function(total, internal)]
pub fn ValListGet(vs: Term<ValList>, idx: Term<Int>) -> Term<Val>;

k::equations! {
    for ValListGet;
    use ValListCtor::*;

    vl_get_zero: (Cons(h, _), 0) => h;
    #[k::requires(idx > 0)]
    vl_get_succ: (Cons(_, t), idx) => ValListGet(t, idx - 1);
    #[k::equation(owise)]
    vl_get_oob: (_, _) => ValCtor::ValFuncRef(-1);
}

#[k::function(total, internal)]
pub fn AppendResultList(a: Term<ResultList>, b: Term<ResultList>) -> Term<ResultList>;

k::equations! {
    for AppendResultList;
    use ResultListCtor::*;

    append_rl_nil:  (Nil(), b) => b;
    append_rl_cons: (Cons(h, t), b) => Cons(h, AppendResultList(t, b));
}

#[k::function(total, internal)]
pub fn NormalizeRefAddr(a: Term<Int>) -> Term<Int> {
    if a >= 0 { 0 } else { -1 }
}

#[k::function(total, internal)]
pub fn NormalizeCoreResultVal(v: Term<Val>) -> Term<Val>;

k::equations! {
    for NormalizeCoreResultVal;
    use ValCtor::*;

    ncrv_funcref:   ValFuncRef(a) => ValFuncRef(NormalizeRefAddr(a));
    ncrv_externref: ValExternRef(a) => ValExternRef(NormalizeRefAddr(a));
    #[k::equation(owise)]
    ncrv_other:     v => v;
}

#[k::function(total, internal)]
pub fn NormalizeResultItem(item: Term<ResultItem>) -> Term<ResultItem>;

k::equations! {
    for NormalizeResultItem;

    nri_core: ResultItemCtor::CoreRes(v) => ResultItemCtor::CoreRes(NormalizeCoreResultVal(v));
    #[k::equation(owise)]
    nri_other: r => r;
}

#[k::function(total, internal)]
pub fn NormalizeResultList(rs: Term<ResultList>) -> Term<ResultList>;

k::equations! {
    for NormalizeResultList;
    use ResultListCtor::*;

    nrl_nil:  Nil() => Nil();
    nrl_cons: Cons(h, t) => Cons(NormalizeResultItem(h), NormalizeResultList(t));
}

#[k::function(total, internal)]
pub fn MatchResultItem(actual: Term<ResultItem>, expected: Term<ResultItem>) -> Term<Bool>;

k::equations! {
    for MatchResultItem;
    use ResultItemCtor::*;
    use ValCtor::*;

    mri_any_func:   (CoreRes(ValFuncRef(a)), CoreAnyFuncRef()) => a >= 0;
    mri_any_extern: (CoreRes(ValExternRef(a)), CoreAnyExternRef()) => a >= 0;
    #[k::equation(owise)]
    mri_eq:         (a, e) => a.eq::<K>(e);
}

#[k::function(total, internal)]
pub fn MatchResultList(actual: Term<ResultList>, expected: Term<ResultList>) -> Term<Bool>;

k::equations! {
    for MatchResultList;
    use ResultListCtor::*;

    mrl_nil:  (Nil(), Nil()) => true;
    mrl_cons: (Cons(ah, at), Cons(eh, et)) => MatchResultItem(ah, eh) && MatchResultList(at, et);
    #[k::equation(owise)]
    mrl_ne:   (_, _) => false;
}

#[k::function(total, internal)]
pub fn ValListToResults(vs: Term<ValList>) -> Term<ResultList>;

k::equations! {
    for ValListToResults;
    use ValListCtor::*;

    vl_to_res_nil:  Nil() => ResultListCtor::Nil();
    vl_to_res_cons: Cons(h, t) => ResultListCtor::Cons(ResultItemCtor::CoreRes(h), ValListToResults(t));
}

#[k::function(total, internal)]
pub fn CompValListToResults(vs: Term<CompValList>) -> Term<ResultList>;

k::equations! {
    for CompValListToResults;
    use CompValListCtor::*;

    cvl_to_res_nil:  Nil() => ResultListCtor::Nil();
    cvl_to_res_cons: Cons(h, t) => ResultListCtor::Cons(ResultItemCtor::CompRes(h), CompValListToResults(t));
}

#[k::function(total, internal)]
pub fn ResultsToValList(rs: Term<ResultList>) -> Term<ValList>;

k::equations! {
    for ResultsToValList;
    use ResultListCtor::*;

    res_to_vl_nil:  Nil() => ValListCtor::Nil();
    res_to_vl_core: Cons(ResultItemCtor::CoreRes(v), t) => ValListCtor::Cons(v, ResultsToValList(t));
    #[k::equation(owise)]
    res_to_vl_other: _ => ValListCtor::Nil();
}

#[k::function(total, internal)]
pub fn ResultsToCompValList(rs: Term<ResultList>) -> Term<CompValList>;

k::equations! {
    for ResultsToCompValList;
    use ResultListCtor::*;

    res_to_cvl_nil:  Nil() => CompValListCtor::Nil();
    res_to_cvl_comp: Cons(ResultItemCtor::CompRes(v), t) => CompValListCtor::Cons(v, ResultsToCompValList(t));
    #[k::equation(owise)]
    res_to_cvl_other: _ => CompValListCtor::Nil();
}

/// Bind a `ValList` into a `Map<Int, Val>` starting at index `idx`.
#[k::function(total, internal)]
pub fn BindLocals(
    idx: Term<Int>,
    vals: Term<ValList>,
    m: Term<Map<Int, Val>>,
) -> Term<Map<Int, Val>>;

k::equations! {
    for BindLocals;
    use ValListCtor::*;

    bind_locals_nil:  (_, Nil(), m) => m;
    bind_locals_cons: (idx, Cons(v, rest), m) => BindLocals(idx + 1, rest, map::update(m, idx, v));
}

/// Convert `WasmStrings` concrete syntax into a `StrList`.
#[k::function(total, internal)]
pub fn DecodeStrList(ss: Term<crate::lexical::WasmStrings>) -> Term<StrList>;

k::equations! {
    for DecodeStrList;

    decode_sl_cons: crate::lexical::WasmStringsSeq::Cons(h, t) => StrListCtor::Cons(DecodeWasmString(h), DecodeStrList(t));
    #[k::requires(k::is!(crate::lexical::WasmString, s))]
    decode_sl_one: s => StrListCtor::Cons(DecodeWasmString(s), StrListCtor::Nil());
    #[k::equation(owise)]
    decode_sl_other: _ => StrListCtor::Nil();
}

/// Concatenate all `WasmStrings` byte literals into one `Bytes` buffer.
#[k::function(total, internal)]
pub fn DecodeWasmStringsBytes(ss: Term<crate::lexical::WasmStrings>) -> Term<Bytes>;

k::equations! {
    for DecodeWasmStringsBytes;

    decode_wsb_cons: crate::lexical::WasmStringsSeq::Cons(h, t) => bytes::concat(tokens::DecodeWasmBytes(h), DecodeWasmStringsBytes(t));
    #[k::requires(k::is!(crate::lexical::WasmString, s))]
    decode_wsb_one: s => tokens::DecodeWasmBytes(s);
    #[k::equation(owise)]
    decode_wsb_other: _ => bytes::empty();
}

// ---------------------------------------------------------------------------
// Evaluating WAST ScriptVal / ScriptVals literals into ResultList
// ---------------------------------------------------------------------------

#[k::function(total, internal)]
pub fn Fits32(n: Term<Int>) -> Term<Bool> {
    n >= 0 - POW31 && n < POW32
}

#[k::function(total, internal)]
pub fn Fits64(n: Term<Int>) -> Term<Bool> {
    n >= 0 - POW63 && n < POW64
}

#[k::function(total, internal)]
pub fn ScriptLiteralFits(value: Term<ScriptVal>) -> Term<Bool>;

k::equations! {
    for ScriptLiteralFits;
    use ScriptValSyntax::*;
    literal32: I32Const(n) => Fits32(DecodeIntVal(n));
    literal64: I64Const(n) => Fits64(DecodeIntVal(n));
    #[k::equation(owise)]
    other_literal: _ => true;
}

#[k::function(total, internal)]
pub fn ScriptLiteralsFit(values: Term<ScriptVals>) -> Term<Bool>;

k::equations! {
    for ScriptLiteralsFit;
    literal_list: ScriptValsSeq::Cons(h, t) => ScriptLiteralFits(h) && ScriptLiteralsFit(t);
    #[k::requires(k::is!(ScriptVal, v))]
    one_literal: v => ScriptLiteralFits(v);
    #[k::equation(owise)]
    other_literals: _ => false;
}

#[k::function(total, internal)]
pub fn EvalScriptVal(v: Term<ScriptVal>) -> Term<ResultItem>;

k::equations! {
    for EvalScriptVal;
    use ResultItemCtor::*;
    use ScriptValSyntax::*;
    use ValCtor::*;

    esv_i32: I32Const(n) => CoreRes(ValI32(Chop32(DecodeIntVal(n))));
    esv_i64: I64Const(n) => CoreRes(ValI64(Chop64(DecodeIntVal(n))));
    esv_ref_null_func: RefNull(RefTypesHeapType::Func()) => CoreRes(ValFuncRef(-1));
    esv_ref_null_ext:  RefNull(RefTypesHeapType::Extern()) => CoreRes(ValExternRef(-1));
    esv_ref_func_any:  RefFuncAny() => CoreAnyFuncRef();
    esv_ref_ext_any:   RefExternAny() => CoreAnyExternRef();
    esv_ref_extern:    RefExtern(n) => CoreRes(ValExternRef(DecodeNat(n)));
    esv_comp: CompVal(cv) => CompRes(EvalCompScriptVal(cv));
}

#[k::function(total, internal)]
pub fn EvalCompScriptVal(v: Term<CompScriptVal>) -> Term<CompVal>;

k::equations! {
    for EvalCompScriptVal;
    use CompScriptValSyntax::*;
    use CompValCtor::*;
    use OptCompValCtor::*;

    ecsv_bool: BoolConst(b) => CVBool(b);
    ecsv_s8:  S8Const(n) => CVS8(DecodeIntVal(n));
    ecsv_u8:  U8Const(n) => CVU8(DecodeNat(n));
    ecsv_s16: S16Const(n) => CVS16(DecodeIntVal(n));
    ecsv_u16: U16Const(n) => CVU16(DecodeNat(n));
    ecsv_s32: S32Const(n) => CVS32(DecodeIntVal(n));
    ecsv_u32: U32Const(n) => CVU32(DecodeNat(n));
    ecsv_s64: S64Const(n) => CVS64(DecodeIntVal(n));
    ecsv_u64: U64Const(n) => CVU64(DecodeNat(n));
    ecsv_char: CharConst(s) => CVChar(DecodeWasmChar(s));
    ecsv_str: StrConst(s) => CVString(tokens::DecodeWasmBytes(s));

    ecsv_list_empty: ListEmpty() => CVList(CompValListCtor::Nil());
    ecsv_list: List(elems) => CVList(ResultsToCompValList(EvalScriptVals(elems)));
    ecsv_record: Record(fields) => CVRecord(EvalScriptRecordFields(fields));
    ecsv_tuple: Tuple(elems) => CVTuple(ResultsToCompValList(EvalScriptVals(elems)));
    ecsv_var_unit: VariantUnit(c) => CVVariant(DecodeWasmString(c), OptNone());
    ecsv_var_pay:  VariantPayload(c, p) => CVVariant(DecodeWasmString(c), OptSome(ExtractCompVal(EvalScriptVal(p))));
    ecsv_enum: Enum(c) => CVEnum(DecodeWasmString(c));
    ecsv_flags_empty: FlagsEmpty() => CVFlags(StrListCtor::Nil());
    ecsv_flags: Flags(ns) => CVFlags(DecodeStrList(ns));
    ecsv_opt_none: OptionNone() => CVOptionNone();
    ecsv_opt_some: OptionSome(x) => CVOptionSome(ExtractCompVal(EvalScriptVal(x)));
    ecsv_res_ok_u: ResultOkUnit() => CVResultOk(OptNone());
    ecsv_res_ok:   ResultOk(x) => CVResultOk(OptSome(ExtractCompVal(EvalScriptVal(x))));
    ecsv_res_err_u: ResultErrUnit() => CVResultErr(OptNone());
    ecsv_res_err:   ResultErr(x) => CVResultErr(OptSome(ExtractCompVal(EvalScriptVal(x))));
}

#[k::function(total, internal)]
pub fn ExtractCompVal(r: Term<ResultItem>) -> Term<CompVal>;

k::equations! {
    for ExtractCompVal;

    extract_cv_comp: ResultItemCtor::CompRes(v) => v;
    #[k::equation(owise)]
    extract_cv_other: _ => CompValCtor::CVBool(false);
}

#[k::function(total, internal)]
pub fn EvalScriptVals(vs: Term<ScriptVals>) -> Term<ResultList>;

k::equations! {
    for EvalScriptVals;

    eval_svs_cons: ScriptValsSeq::Cons(h, t) => ResultListCtor::Cons(EvalScriptVal(h), EvalScriptVals(t));
    #[k::requires(k::is!(ScriptVal, v))]
    eval_svs_one: v => ResultListCtor::Cons(EvalScriptVal(v), ResultListCtor::Nil());
    #[k::equation(owise)]
    eval_svs_other: _ => ResultListCtor::Nil();
}

#[k::function(total, internal)]
pub fn EvalScriptRecordFields(fs: Term<ScriptRecordFields>) -> Term<CompFieldValList>;

k::equations! {
    for EvalScriptRecordFields;

    eval_srf_cons: ScriptRecordFieldsSeq::Cons(ScriptRecordFieldSyntax::Field(n, v), t) =>
        CompFieldValListCtor::Cons(
            CompFieldValCtor::Field(DecodeWasmString(n), EvalCompScriptVal(v)),
            EvalScriptRecordFields(t),
        );
    #[k::requires(k::is!(ScriptRecordField, f))]
    eval_srf_one: f => EvalSingleScriptRecordField(f);
    #[k::equation(owise)]
    eval_srf_other: _ => CompFieldValListCtor::Nil();
}

#[k::function(total, internal)]
pub fn EvalSingleScriptRecordField(f: Term<ScriptRecordField>) -> Term<CompFieldValList>;

k::equations! {
    for EvalSingleScriptRecordField;

    eval_one_srf: ScriptRecordFieldSyntax::Field(n, v) =>
        CompFieldValListCtor::Cons(
            CompFieldValCtor::Field(DecodeWasmString(n), EvalCompScriptVal(v)),
            CompFieldValListCtor::Nil(),
        );
}

// ---------------------------------------------------------------------------
// Top-level WAST script rules & trap unwinding
// ---------------------------------------------------------------------------

k::rules! {
    for WasmMachine;
    use ExecControlCtor::*;
    use ExecStatusCtor::*;
    use InvokeActionSyntax::*;
    use ScriptCmdSyntax::*;
    use TrapStopCtor::*;

    // Sequence top-level script commands.
    script_cons: {
        k: [WasmDocumentSeq::Cons(head, tail), ..],
        status: Running(),
    } => {
        k: [head, tail, ..],
        status: Running(),
    };

    // Normal script completion.
    script_done: {
        k: [ScriptDone(), ..],
        results: r,
        status: Running(),
    } => {
        k: [..],
        results: NormalizeResultList(r),
        status: Done(),
    };

    // `(register "name")` — bind active instance under import name.
    script_register: {
        k: [Register(name), ..],
        activeinst: inst,
        namedinsts: named,
        status: Running(),
    } => {
        k: [..],
        activeinst: inst,
        namedinsts: map::update(named, DecodeWasmString(name), inst),
        status: Running(),
    };

    // `(register "name" $id)` — bind `$id`-named instance under import name.
    #[k::requires(map::in_keys(IdToString(id), named) && k::is!(RegInst, map::get(named, IdToString(id))))]
    script_register_named: {
        k: [RegisterNamed(name, id), ..],
        script_ids: named, namedinsts: registered,
        status: Running(),
    } => {
        k: [..],
        namedinsts: map::update(registered, DecodeWasmString(name), map::get(named, IdToString(id))),
        status: Running(),
    };

    // `(invoke "name" <args>?)` on active instance.
    script_invoke: {
        k: [Invoke(name), ..],
        activeinst: inst,
        status: Running(),
    } => {
        k: [InvokeInst(inst, DecodeWasmString(name), ResultListCtor::Nil()), ..],
        activeinst: inst,
        status: Running(),
    };

    #[k::requires(!ScriptLiteralsFit(values))]
    script_invoke_args_out_of_range: {
        k: [InvokeArgs(_, values), ..], status: Running(),
    } => { k: [..], status: Trapped("integer literal out of range") };

    #[k::requires(ScriptLiteralsFit(args))]
    script_invoke_args: {
        k: [InvokeArgs(name, args), ..],
        activeinst: inst,
        status: Running(),
    } => {
        k: [InvokeInst(inst, DecodeWasmString(name), EvalScriptVals(args)), ..],
        activeinst: inst,
        status: Running(),
    };

    // `(invoke $id "name" <args>?)` on named instance.
    #[k::requires(map::in_keys(IdToString(id), named) && k::is!(RegInst, map::get(named, IdToString(id))))]
    script_invoke_named: {
        k: [InvokeNamed(id, name), ..],
        script_ids: named,
        status: Running(),
    } => {
        k: [InvokeInst(map::get(named, IdToString(id)), DecodeWasmString(name), ResultListCtor::Nil()), ..],
        script_ids: named,
        status: Running(),
    };

    #[k::requires(!ScriptLiteralsFit(args))]
    script_invoke_named_args_out_of_range: {
        k: [InvokeNamedArgs(_, _, args), ..], status: Running(),
    } => { k: [..], status: Trapped("integer literal out of range") };

    #[k::requires(ScriptLiteralsFit(args) && map::in_keys(IdToString(id), named) && k::is!(RegInst, map::get(named, IdToString(id))))]
    script_invoke_named_args: {
        k: [InvokeNamedArgs(id, name, args), ..],
        script_ids: named,
        status: Running(),
    } => {
        k: [InvokeInst(map::get(named, IdToString(id)), DecodeWasmString(name), EvalScriptVals(args)), ..],
        script_ids: named,
        status: Running(),
    };

    // `(assert_return (invoke ...) <expected>?)`
    script_assert_return_empty: {
        k: [AssertReturnEmpty(action), ..],
        results: saved,
        status: Running(),
    } => {
        k: [action, CheckAssertReturn(ResultListCtor::Nil(), saved), ..],
        results: ResultListCtor::Nil(),
        status: Running(),
    };

    #[k::requires(!ScriptLiteralsFit(values))]
    script_assert_return_out_of_range: {
        k: [AssertReturn(_, values), ..], status: Running(),
    } => { k: [..], status: Trapped("integer literal out of range") };

    #[k::requires(ScriptLiteralsFit(expected))]
    script_assert_return: {
        k: [AssertReturn(action, expected), ..],
        results: saved,
        status: Running(),
    } => {
        k: [action, CheckAssertReturn(EvalScriptVals(expected), saved), ..],
        results: ResultListCtor::Nil(),
        status: Running(),
    };

    #[k::requires(MatchResultList(actual, expected))]
    check_assert_return_ok: {
        k: [CheckAssertReturn(expected, saved), ..],
        results: actual,
        status: Running(),
    } => {
        k: [..],
        results: AppendResultList(saved, NormalizeResultList(actual)),
        status: Running(),
    };

    #[k::requires(!MatchResultList(actual, expected))]
    check_assert_return_fail: {
        k: [CheckAssertReturn(expected, _), ..],
        results: actual,
        status: Running(),
    } => {
        k: [Trap("assert_return mismatch"), ..],
        results: actual,
        status: Running(),
    };

    // `(assert_trap (invoke ...) <msg>)`
    script_assert_trap_msg: {
        k: [AssertTrapMsg(action, _), ..],
        valstack: s,
        locals: l,
        curmod: m,
        results: r,
        status: Running(),
    } => {
        k: [action, TrapHandler(s, l, m, r), ..],
        valstack: s,
        locals: l,
        curmod: m,
        results: ResultListCtor::Nil(),
        status: Running(),
    };

    // Action completed without trapping inside `assert_trap`: fail!
    assert_trap_did_not_trap: {
        k: [TrapHandler(_, _, _, _), ..],
        status: Running(),
    } => {
        k: [Trap("assert_trap expected a trap"), ..],
        status: Running(),
    };

    // Trap caught by `assert_trap` handler: unwind stack/locals/results and continue,
    // leaving store & component-instance poisoning intact!
    trap_caught_by_handler: {
        k: [Trap(_), TrapHandler(s, l, m, r), ..],
        valstack: _,
        locals: _,
        curmod: _,
        results: _,
        status: Running(),
    } => {
        k: [..],
        valstack: s,
        locals: l,
        curmod: m,
        results: r,
        status: Running(),
    };

    // Uncaught trap reaches end of script: transition to `Trapped`.
    trap_reaches_end: {
        k: [Trap(msg), ScriptDone(), ..],
        status: Running(),
    } => {
        k: [..],
        status: Trapped(msg),
    };

    // Trap unwinds past any non-TrapStop item on `<k>`.
    #[k::rule(owise)]
    #[k::requires(!k::is!(TrapStop, next))]
    trap_unwind: {
        k: [Trap(msg), next, ..],
        status: Running(),
    } => {
        k: [Trap(msg), ..],
        status: Running(),
    };
}
