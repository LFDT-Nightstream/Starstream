//! WAST-style execution script harness syntax on top of `WasmDocument`, aligned
//! with Bytecode Alliance's `wast` crate (Core + Component Model `WastVal`).
//!
//! A single `(module ...)` or `(component ...)` remains a valid `WasmDocument`
//! (via `Module: ScriptCmd`, `Component: ScriptCmd`, `ScriptCmd: WasmDocument`),
//! while multi-command scripts can sequence instantiations, instance
//! registration (`(register ...)`), function invocations (`(invoke ...)`), and
//! assertions (`(assert_return ...)`, `(assert_trap ...)`).

use crate::core::HeapType;
use crate::lexical::{Index, IntVal, NatLit, WasmId, WasmString, WasmStrings};
use crate::{ScriptCmd, ScriptCmdSort, WasmDocument};

k::sorts! {
    // Non-empty sequence of parenthesized value literals used in `(invoke ...)` and `(assert_return ...)`.
    ScriptVals;
    // A single parenthesized core or component value literal in a script command.
    ScriptVal: ScriptVals;
    // An unparenthesized Component Model `WastVal` expression (`bool.const true`, `u32.const 1`, ...).
    // Appears wrapped in `(...)` as a `ScriptVal` and bare inside `(field "name" <CompScriptVal>)`.
    CompScriptVal;
    // Non-empty sequence of `(field "name" <CompScriptVal>)` entries in `(record.const ...)`.
    ScriptRecordFields;
    // A single `(field "name" <CompScriptVal>)` entry in `(record.const ...)`.
    ScriptRecordField: ScriptRecordFields;
    // An `(invoke ...)` action, usable standalone as a `ScriptCmd` or inside assertions.
    InvokeAction: ScriptCmd;
}

/// Non-empty sequence of script commands (`ScriptCmd+`).
#[k::constructors(sort = WasmDocument, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum WasmDocumentSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ScriptCmd, tail: WasmDocument },
}

/// Non-empty sequence of script value literals (`ScriptVal+`).
#[k::constructors(sort = ScriptVals, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ScriptValsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: ScriptVal, tail: ScriptVals },
}

/// Non-empty sequence of record field literals (`ScriptRecordField+`).
#[k::constructors(sort = ScriptRecordFields, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum ScriptRecordFieldsSeq {
    #[k::syntax("{head} {tail}")]
    Cons {
        head: ScriptRecordField,
        tail: ScriptRecordFields,
    },
}

/// Field entry inside `(record.const ...)`, matching `wast::component::WastVal::Record`:
/// `(field "name" u32.const 1)`.
#[k::constructors(sort = ScriptRecordField, result = k::KResult)]
#[rustfmt::skip]
pub enum ScriptRecordFieldSyntax {
    #[k::syntax("(field {name} {val})")]
    Field { name: WasmString, val: CompScriptVal },
}

/// Unparenthesized Component Model value expressions matching `wast::component::WastVal`.
#[k::constructors(sort = CompScriptVal, result = k::KResult)]
#[rustfmt::skip]
pub enum CompScriptValSyntax {
    // -- Primitives --
    #[k::syntax("bool.const {value}")] BoolConst { value: k::builtin::Bool },
    #[k::syntax("s8.const {value}")] S8Const { value: IntVal },
    #[k::syntax("u8.const {value}")] U8Const { value: NatLit },
    #[k::syntax("s16.const {value}")] S16Const { value: IntVal },
    #[k::syntax("u16.const {value}")] U16Const { value: NatLit },
    #[k::syntax("s32.const {value}")] S32Const { value: IntVal },
    #[k::syntax("u32.const {value}")] U32Const { value: NatLit },
    #[k::syntax("s64.const {value}")] S64Const { value: IntVal },
    #[k::syntax("u64.const {value}")] U64Const { value: NatLit },
    #[k::syntax("char.const {value}")] CharConst { value: WasmString },
    #[k::syntax("str.const {value}")] StrConst { value: WasmString },

    // -- Compound values --
    #[k::syntax("list.const")] ListEmpty(),
    #[k::syntax("list.const {elems}")] List { elems: ScriptVals },
    #[k::syntax("record.const")] RecordEmpty(),
    #[k::syntax("record.const {fields}")] Record { fields: ScriptRecordFields },
    #[k::syntax("tuple.const")] TupleEmpty(),
    #[k::syntax("tuple.const {elems}")] Tuple { elems: ScriptVals },
    #[k::syntax("variant.const {case}")] VariantUnit { case: WasmString },
    #[k::syntax("variant.const {case} {val}")] VariantPayload { case: WasmString, val: ScriptVal },
    #[k::syntax("enum.const {case}")] Enum { case: WasmString },
    #[k::syntax("flags.const")] FlagsEmpty(),
    #[k::syntax("flags.const {names}")] Flags { names: WasmStrings },
    #[k::syntax("option.none")] OptionNone(),
    #[k::syntax("option.some {val}")] OptionSome { val: ScriptVal },
    #[k::syntax("result.ok")] ResultOkUnit(),
    #[k::syntax("result.ok {val}")] ResultOk { val: ScriptVal },
    #[k::syntax("result.err")] ResultErrUnit(),
    #[k::syntax("result.err {val}")] ResultErr { val: ScriptVal },
}

/// Parenthesized Core and Component Model value literals for `(invoke ...)` and `(assert_return ...)`.
#[k::constructors(sort = ScriptVal, result = k::KResult)]
#[rustfmt::skip]
pub enum ScriptValSyntax {
    // -- Core Wasm values --
    #[k::syntax("(i32.const {value})")] I32Const { value: IntVal },
    #[k::syntax("(i64.const {value})")] I64Const { value: IntVal },
    #[k::syntax("(ref.null {hty})")] RefNull { hty: HeapType },
    #[k::syntax("(ref.func)")] RefFuncAny(),
    #[k::syntax("(ref.func {func})")] RefFunc { func: Index },

    // -- Component Model values --
    #[k::syntax("({val})")] CompVal { val: CompScriptVal },
}

/// Function invocation actions: `(invoke [$id] "export" <val>*)`.
#[k::constructors(sort = InvokeAction, result = k::KResult)]
#[rustfmt::skip]
pub enum InvokeActionSyntax {
    #[k::syntax("(invoke {name})")]
    Invoke { name: WasmString },
    #[k::syntax("(invoke {name} {args})")]
    InvokeArgs { name: WasmString, args: ScriptVals },
    #[k::syntax("(invoke {instance} {name})")]
    InvokeNamed { instance: WasmId, name: WasmString },
    #[k::syntax("(invoke {instance} {name} {args})")]
    InvokeNamedArgs {
        instance: WasmId,
        name: WasmString,
        args: ScriptVals,
    },
}

/// Script-level commands beyond `(module ...)`, `(component ...)`, and `(invoke ...)`.
#[k::constructors(sort = ScriptCmd, result = k::KResult)]
#[rustfmt::skip]
pub enum ScriptCmdSyntax {
    /// Register the current active instance under an import name.
    #[k::syntax("(register {name})")]
    Register { name: WasmString },
    /// Register a `$id`-named instance under an import name.
    #[k::syntax("(register {name} {instance})")]
    RegisterNamed { name: WasmString, instance: WasmId },

    /// Assert that an invocation completes with zero return values.
    #[k::syntax("(assert_return {action})")]
    AssertReturnEmpty { action: InvokeAction },
    /// Assert that an invocation completes with the expected return values.
    #[k::syntax("(assert_return {action} {expected})")]
    AssertReturn {
        action: InvokeAction,
        expected: ScriptVals,
    },

    /// Assert that an invocation traps.
    #[k::syntax("(assert_trap {action})")]
    AssertTrap { action: InvokeAction },
    /// Assert that an invocation traps (with an informational message string).
    #[k::syntax("(assert_trap {action} {msg})")]
    AssertTrapMsg {
        action: InvokeAction,
        msg: WasmString,
    },
}
