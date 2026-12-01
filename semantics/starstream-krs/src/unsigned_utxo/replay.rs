//! Replay methods on the persisted state of an unsigned UTXO.

use super::*;
use crate::{Execution, Value};

k::sorts! { ReplayContext; }

#[k::constructors(sort = ReplayContext, result = k::KResult, internal)]
pub enum ReplayDefinition {
    #[k::syntax("#utxoReplayContext({fields}, {methods}, {event}, {value}, {hashes})")]
    Context {
        fields: UnsignedFields,
        methods: UnsignedMethods,
        event: string::String,
        value: Expr,
        hashes: List<string::String>,
    },
}

#[k::constructors(sort = Execution, result = k::KResult, internal)]
#[k::precedence((BeginReplay, NextReplay, InvokeReplay, RecordReplay))]
#[allow(
    clippy::enum_variant_names,
    reason = "variant names identify the corresponding K constructors"
)]
pub enum ReplayControl {
    #[k::syntax("#beginUtxoReplay({context})")]
    BeginReplay { context: ReplayContext },
    #[k::syntax("#nextUtxoReplay({context}, {dropped})")]
    NextReplay {
        context: ReplayContext,
        dropped: Bool,
    },
    #[k::syntax("#invokeUtxoReplay({context}, {methods}, {call}, {dropped})")]
    InvokeReplay {
        context: ReplayContext,
        methods: UnsignedMethods,
        call: ReplayCall,
        dropped: Bool,
    },
    #[k::syntax("#recordUtxoReplay({context}, {method}, {dropped})")]
    RecordReplay {
        context: ReplayContext,
        method: Id,
        dropped: Bool,
    },
}

k::rules! {
    for Machine;
    use ReplayControl::*;
    use ReplayDefinition::Context;
    use ReplayInput::*;
    use UnsignedControl::{Complete, Initialize, Write};
    use UnsignedMethod::{Assign, Getter, Resume};
    use UnsignedUtxoDeclaration::UnsignedUtxo;
    use UnsignedUtxoProgram::UnsignedAbi;

    #[k::rule(priority = 35)]
    #[k::requires(list::size(calls) > 0)]
    enter_utxo_replay: {
        k: [UnsignedAbi(abi, members, UnsignedUtxo(_, fields, ctor, abi, event, value, abi, methods, entry)), ..],
        constructor_entry: ctor, replay_utxo_methods: calls, arguments: [],
        utxo_exports: _, utxo_method_exports: _, script_exports: _,
    } => {
        k: [Initialize(fields, BeginReplay(Context(fields, methods, EventName(abi, event),
            value, UnsignedMethodHashes(members)))), ..],
        utxo_exports: 1, utxo_method_exports: UnsignedMethodCount(members),
        script_exports: crate::EntryScriptCount(entry),
    };
    record_replay_initial_state: {
        k: [BeginReplay(Context(fields, methods, event, value, hashes)), ..],
        storage_slots, storage, utxo_details: _,
    } => {
        k: [NextReplay(Context(fields, methods, event, value, hashes), false), ..],
        utxo_details: ReplaySnapshot(fields, storage_slots, storage, false, hashes),
    };
    next_utxo_replay: {
        k: [NextReplay(Context(fields, methods, event, value, hashes), dropped), ..],
        replay_utxo_methods: [call, remaining @ ..],
    } => {
        k: [InvokeReplay(Context(fields, methods, event, value, hashes), methods, call, dropped), ..],
        replay_utxo_methods: remaining,
    };
    invoke_replay_getter: {
        k: [InvokeReplay(context, Getter(method, value, _), ReplayWithoutArgument(method), dropped), ..],
        storage_slots, storage,
    } => {
        k: [EvaluateUnsigned(value, map::empty(), storage_slots, storage), RecordReplay(context, method, dropped), ..],
    };
    #[k::rule(owise)]
    search_replay_after_getter: {
        k: [InvokeReplay(context, Getter(_, _, rest), call, dropped), ..],
    } => { k: [InvokeReplay(context, rest, call, dropped), ..] };
    invoke_replay_assignment: {
        k: [InvokeReplay(context, Assign(method, parameter, target, value, _), ReplayWithArgument(method, argument), dropped), ..],
        storage_slots, storage,
    } => {
        k: [Write(map::get(storage_slots, target), EvaluateUnsigned(value,
            map::update(map::empty(), parameter, argument), storage_slots, storage)),
            RecordReplay(context, method, dropped), ..],
    };
    #[k::rule(owise)]
    search_replay_after_assignment: {
        k: [InvokeReplay(context, Assign(_, _, _, _, rest), call, dropped), ..],
    } => { k: [InvokeReplay(context, rest, call, dropped), ..] };
    invoke_replay_resume: {
        k: [InvokeReplay(Context(fields, methods, event, value, hashes), Resume(method),
            ReplayWithoutArgument(method), false), ..],
        storage_slots, storage,
    } => {
        k: [Complete(event, EvaluateUnsigned(value, map::empty(), storage_slots, storage)),
            RecordReplay(Context(fields, methods, event, value, hashes), method, true), ..],
    };
    record_utxo_replay_step: {
        k: [result, RecordReplay(Context(fields, methods, event, value, hashes), method, dropped), ..],
        utxo_details: trace, storage_slots, storage,
    } => {
        k: [NextReplay(Context(fields, methods, event, value, hashes), dropped), ..],
        utxo_details: list::concat(trace, list::concat(list::item(string::concat("call:", crate::RecordWitName(method))),
            list::concat(list::item(ReplayResult(result)), ReplaySnapshot(fields, storage_slots, storage, dropped, hashes)))),
    } where result: Value;
    finish_utxo_replay: {
        k: [NextReplay(_, true)], replay_utxo_methods: [], outcome: "",
    } => { outcome: "consumed" };
}

#[k::function(partial, internal)]
pub fn ReplayResult(result: k::Term<Value>) -> k::Term<string::String>;

k::equations! {
    for ReplayResult;
    describe_unit_replay_result: (UnitValue::Unit()) => "result:unit";
}

#[k::equation]
fn describe_u64_replay_result(
    value: Int,
    k::term![ReplayResult(value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat("result:u64:", string::from_int(value))
}

#[k::function(partial, internal)]
pub fn ReplaySnapshot(
    fields: k::Term<UnsignedFields>,
    slots: k::Term<Map<Id, Int>>,
    storage: k::Term<Map<Int, Int>>,
    dropped: k::Term<Bool>,
    hashes: k::Term<List<string::String>>,
) -> k::Term<List<string::String>> {
    list::concat(
        list::item("yield:i32:1"),
        list::concat(
            UnsignedStorageWords(fields, slots, storage),
            ReplayContinuation(dropped, hashes),
        ),
    )
}

#[k::function(total, internal)]
pub fn ReplayContinuation(
    dropped: k::Term<Bool>,
    hashes: k::Term<List<string::String>>,
) -> k::Term<List<string::String>> {
    if dropped {
        list::concat(
            list::item("yield1:i32:0"),
            list::concat(list::item("yield1-v1:i32:0"), list::item("dropped:true")),
        )
    } else {
        list::concat(
            list::item("yield1:i32:1"),
            list::concat(
                list::item("yield1-v1:i32:2"),
                list::concat(list::item("dropped:false"), hashes),
            ),
        )
    }
}
