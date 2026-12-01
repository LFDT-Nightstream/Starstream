//! Dynamically scoped, resumable effect handlers.
use crate::*;
use k::builtin::{Bool, Id, Int, List, Map, list, map, string};

#[k::function(total, internal)]
pub fn FitsUnsigned32(value: k::Term<Int>) -> k::Term<Bool> {
    value >= 0 && value <= 4294967295
}

#[k::constructors(sort = EffectDefinition, result = KResult)]
#[k::precedence((UnitEffect, Unsigned32Effect))]
pub enum EffectDeclaration {
    #[k::syntax("effect {name}();")]
    UnitEffect { name: Id },
    #[k::syntax("effect {name}({parameter}: u32) -> u32;")]
    Unsigned32Effect { name: Id, parameter: Id },
}

#[k::constructors(sort = EffectMembers, result = KResult)]
#[k::precedence((LastEffect, EffectThenEvent) > right (MoreEffects))]
pub enum EffectMemberList {
    #[k::syntax("{effect}")]
    LastEffect { effect: EffectDefinition },
    #[k::syntax("{effect} {event}")]
    EffectThenEvent {
        effect: EffectDefinition,
        event: EventDefinition,
    },
    #[k::syntax("{effect} {rest}")]
    MoreEffects {
        effect: EffectDefinition,
        rest: EffectMembers,
    },
}

#[k::constructors(sort = EffectHandlers, result = KResult)]
#[k::precedence((LastHandler) > right (MoreHandlers))]
pub enum EffectHandlerList {
    #[k::syntax("{handler}")]
    LastHandler { handler: EffectHandler },
    #[k::syntax("{handler} {rest}")]
    MoreHandlers {
        handler: EffectHandler,
        rest: EffectHandlers,
    },
}

#[k::constructors(sort = EffectHandler, result = KResult)]
#[k::precedence((WithoutBinding, WithBinding))]
pub enum HandlerClause {
    #[k::syntax("with {name}() {body}")]
    WithoutBinding { name: Id, body: EffectHandlerBody },
    #[k::syntax("with {name}({parameter}) {body}")]
    WithBinding {
        name: Id,
        parameter: Id,
        body: EffectHandlerBody,
    },
}

#[k::constructors(sort = EffectHandlerBody, result = KResult)]
#[k::precedence((EmptyHandler, HandlerBlock))]
pub enum HandlerBody {
    #[k::syntax("{{ }}")]
    EmptyHandler(),
    #[k::syntax("{{ {body} }}")]
    HandlerBlock { body: Block },
}

#[k::constructors(sort = EffectInput, result = KResult, internal)]
#[k::precedence((NoEffectInput, Unsigned32Input))]
pub enum RaisedInput {
    #[k::syntax("#noEffectInput")]
    NoEffectInput(),
    #[k::syntax("#unsigned32EffectInput({value})")]
    Unsigned32Input { value: Int },
}

#[k::constructors(sort = EffectFrame, result = KResult, internal)]
pub enum ActiveHandler {
    #[k::syntax("#effectFrame({handlers}, {locals})")]
    Frame {
        handlers: EffectHandlers,
        locals: Map<Id, Int>,
    },
}

#[k::constructors(sort = Execution, result = KResult, internal)]
#[k::precedence((RegisterEffects, LeaveTry, FindHandler, FindClause, CallHandler, OpenHandlerBody, FinishHandler, FinishRoutine, Returning, ReturningValue, UnhandledEffect, SelectAbiUtxoEntry, FinishAbiUtxoScript))]
pub enum EffectControl {
    #[k::syntax("#registerEffects({abi}, {members}, {entry})")]
    RegisterEffects {
        abi: Id,
        members: EffectMembers,
        entry: Program,
    },
    #[k::syntax("#leaveTry({locals})")]
    LeaveTry { locals: Map<Id, Int> },
    #[k::syntax("#findHandler({name}, {input}, {saved})")]
    FindHandler {
        name: Id,
        input: EffectInput,
        saved: List<EffectFrame>,
    },
    #[k::syntax("#findClause({name}, {input}, {saved}, {handlers}, {captured})")]
    FindClause {
        name: Id,
        input: EffectInput,
        saved: List<EffectFrame>,
        handlers: EffectHandlers,
        captured: Map<Id, Int>,
    },
    #[k::syntax("#callHandler({body}, {input}, {saved}, {locals})")]
    CallHandler {
        body: EffectHandlerBody,
        input: EffectInput,
        saved: List<EffectFrame>,
        locals: Map<Id, Int>,
    },
    #[k::syntax("#openHandlerBody({body})")]
    OpenHandlerBody { body: EffectHandlerBody },
    #[k::syntax("#finishHandler({input}, {locals}, {saved})")]
    FinishHandler {
        input: EffectInput,
        locals: Map<Id, Int>,
        saved: List<EffectFrame>,
    },
    #[k::syntax("#finishRoutine({locals})")]
    FinishRoutine { locals: Map<Id, Int> },
    #[k::syntax("#returning")]
    Returning(),
    #[k::syntax("#returningValue({value})")]
    ReturningValue { value: Value },
    #[k::syntax("#unhandledEffect")]
    UnhandledEffect(),
    #[k::syntax("#selectAbiUtxoEntry({entry})")]
    SelectAbiUtxoEntry { entry: Program },
    #[k::syntax("#finishAbiUtxoScript")]
    FinishAbiUtxoScript(),
}

k::rules! {
    for Machine;
    use Declaration::*;
    use Control::{Compiled, LookupNamedTest, RegisterEvent, SelectScript};
    use EffectControl::*;
    use EffectMemberList::*;
    use Expression::{CallImported, CallMain};
    use UnitValue::Unit;

    register_effect_abi: { k: [EffectAbi(abi, members, entry), ..], script_exports: _ } => {
        k: [RegisterEffects(abi, members, entry), ..],
        script_exports: EntryScriptCount(entry),
    };
    register_nested_effect_abi: { k: [SelectScript(EffectAbi(abi, members, entry)), ..] } => {
        k: [RegisterEffects(abi, members, entry), ..],
    };
    more_effect_declarations: { k: [RegisterEffects(abi, MoreEffects(_, rest), entry), ..] } => {
        k: [RegisterEffects(abi, rest, entry), ..],
    };
    last_effect_declaration: { k: [RegisterEffects(_, LastEffect(_), entry), ..] } => {
        k: [SelectScript(entry), ..],
    };
    register_effect_abi_event: {
        k: [RegisterEffects(abi, EffectThenEvent(_, event), entry), ..],
    } => { k: [RegisterEvent(abi, event, entry), ..] };

    #[k::requires(string::eq(ScriptEntryName(name), IdentifierText(entry)))]
    select_effect_unit_script: {
        k: [SelectScript(UnitScript(name, body)), ..], script_entry: entry,
    } => { k: [body, ..] };
    prepare_effect_named_tests: {
        k: [SelectScript(TestsOnly(tests)), ..],
    } => { k: [LookupNamedTest(tests), ..] };
    select_effect_anonymous_test: {
        k: [SelectScript(AnonymousTestOnly(test)), ..], script_entry: k::id!("$anonymous_test"),
    } => { k: [test, ..] };

    select_effect_script_after_private_function: {
        k: [SelectScript(UnitFunctionPrefix(name, body, rest)), ..], private_unit_functions,
    } => {
        k: [SelectScript(rest), ..], private_unit_functions: map::update(private_unit_functions, ScriptEntryName(name), body),
    };
    inspect_unit_function: {
        k: [UnitFunctionWithoutParameters(_, _), ..],
    } => { k: [Compiled(), ..] };
    #[k::rule(priority = 35)]
    #[k::requires(map::in_keys(IdentifierText(name), private_unit_functions))]
    call_private_unit_function: {
        k: [CallImported(name), ..], private_unit_functions, locals,
    } => {
        k: [map::get(private_unit_functions, IdentifierText(name)), FinishRoutine(locals), ..],
        locals: map::empty(),
    };
    #[k::rule(priority = 35)]
    call_private_unit_main: {
        k: [CallMain(), ..], private_unit_functions: { "main" -> body, .. }, locals,
    } => { k: [body, FinishRoutine(locals), ..], locals: map::empty() };
    finish_effect_routine: { k: [value, FinishRoutine(saved), ..], locals: _ } => {
        k: [value, ..], locals: saved,
    } where value: Value;

    #[k::requires(FitsUnsigned32(value))]
    unsigned32_argument: {
        k: [Control::BindParameter(ParameterSyntax::Unsigned32(name)), ..], arguments: [value, remaining @ ..],
    } => {
        k: [StatementSyntax::Bind(name, value), ..], arguments: remaining,
    } where value: Int;
}

k::rules! {
    for Machine;
    use ActiveHandler::Frame;
    use EffectControl::*;
    use EffectHandlerList::*;
    use Expression::{RaiseUnit, RaiseWithInput};
    use HandlerBody::*;
    use HandlerClause::*;
    use RaisedInput::*;
    use StatementSyntax::{Bind, ReturnUnit, ReturnValue, TryEffects};
    use UnitValue::Unit;

    enter_effect_try: {
        k: [TryEffects(body, handlers), ..], effect_frames, locals,
    } => {
        k: [body, LeaveTry(locals), ..],
        effect_frames: list::concat(list::item(Frame(handlers, locals)), effect_frames),
    };
    leave_effect_try: {
        k: [value, LeaveTry(saved), ..], effect_frames: [_, remaining @ ..], locals: _,
    } => {
        k: [Unit(), ..], effect_frames: remaining, locals: saved,
    } where value: Value;

    raise_unit_effect: { k: [RaiseUnit(name), ..], effect_frames } => {
        k: [FindHandler(name, NoEffectInput(), effect_frames), ..],
    };
    #[k::requires(FitsUnsigned32(value))]
    raise_unsigned32_effect: {
        k: [RaiseWithInput(name, value), ..], effect_frames,
    } => {
        k: [FindHandler(name, Unsigned32Input(value), effect_frames), ..],
    } where value: Int;
    search_next_effect_frame: {
        k: [FindHandler(name, input, saved), ..],
        effect_frames: [Frame(handlers, captured), outer @ ..],
    } => {
        k: [FindClause(name, input, saved, handlers, captured), ..], effect_frames: outer,
    };
    no_active_effect_handler: {
        k: [FindHandler(_, _, _), ..], effect_frames: [],
    } => { k: [UnhandledEffect(), ..] };

    first_unit_effect_handler: {
        k: [FindClause(name, NoEffectInput(), saved, MoreHandlers(WithoutBinding(name, body), _), captured), ..], locals,
    } => {
        k: [CallHandler(body, NoEffectInput(), saved, locals), ..], locals: captured,
    };
    last_unit_effect_handler: {
        k: [FindClause(name, NoEffectInput(), saved, LastHandler(WithoutBinding(name, body)), captured), ..], locals,
    } => {
        k: [CallHandler(body, NoEffectInput(), saved, locals), ..], locals: captured,
    };
    first_unsigned32_effect_handler: {
        k: [FindClause(name, Unsigned32Input(value), saved, MoreHandlers(WithBinding(name, parameter, body), _), captured), ..], locals,
    } => {
        k: [Bind(parameter, value), CallHandler(body, Unsigned32Input(value), saved, locals), ..],
        locals: captured,
    };
    last_unsigned32_effect_handler: {
        k: [FindClause(name, Unsigned32Input(value), saved, LastHandler(WithBinding(name, parameter, body)), captured), ..], locals,
    } => {
        k: [Bind(parameter, value), CallHandler(body, Unsigned32Input(value), saved, locals), ..],
        locals: captured,
    };
    #[k::rule(owise)]
    search_next_effect_clause: {
        k: [FindClause(name, input, saved, MoreHandlers(_, rest), captured), ..],
    } => { k: [FindClause(name, input, saved, rest, captured), ..] };
    #[k::rule(owise)]
    no_matching_effect_clause: {
        k: [FindClause(name, input, saved, LastHandler(_), _), ..],
    } => { k: [FindHandler(name, input, saved), ..] };

    call_unit_effect_handler: {
        k: [CallHandler(body, NoEffectInput(), saved, locals), ..],
    } => { k: [OpenHandlerBody(body), FinishHandler(NoEffectInput(), locals, saved), ..] };
    call_unsigned32_effect_handler: {
        k: [Unit(), CallHandler(body, Unsigned32Input(value), saved, locals), ..],
    } => { k: [OpenHandlerBody(body), FinishHandler(Unsigned32Input(value), locals, saved), ..] };
    evaluate_empty_handler: { k: [OpenHandlerBody(EmptyHandler()), ..] } => { k: [Unit(), ..] };
    evaluate_handler_block: {
        k: [OpenHandlerBody(HandlerBlock(body)), ..],
    } => { k: [body, ..] };
    finish_unit_effect_handler: {
        k: [Unit(), FinishHandler(NoEffectInput(), saved_locals, saved_frames), ..], locals: _, effect_frames: _,
    } => {
        k: [Unit(), ..], locals: saved_locals, effect_frames: saved_frames,
    };
    #[k::requires(FitsUnsigned32(value))]
    finish_unsigned32_effect_handler: {
        k: [value, FinishHandler(Unsigned32Input(_), saved_locals, saved_frames), ..], locals: _, effect_frames: _,
    } => {
        k: [value, ..], locals: saved_locals, effect_frames: saved_frames,
    } where value: Int;
    #[k::requires(!FitsUnsigned32(value))]
    overflowing_effect_result: {
        k: [value, FinishHandler(Unsigned32Input(_), _, _), ..],
    } => { k: [Expression::Error(), ..] } where value: Int;

    return_unit: { k: [ReturnUnit(), ..] } => { k: [Returning(), ..] };
    return_through_try: {
        k: [Returning(), LeaveTry(saved), ..], effect_frames: [_, remaining @ ..], locals: _,
    } => {
        k: [Returning(), ..], effect_frames: remaining, locals: saved,
    };
    return_from_routine: {
        k: [Returning(), FinishRoutine(saved), ..], locals: _,
    } => { k: [Unit(), ..], locals: saved };
    return_from_handler: {
        k: [Returning(), FinishHandler(NoEffectInput(), saved_locals, saved_frames), ..], locals: _, effect_frames: _,
    } => { k: [Unit(), ..], locals: saved_locals, effect_frames: saved_frames };
    #[k::rule(owise)]
    skip_on_return: {
        k: [Returning(), _, ..],
    } => { k: [Returning(), ..] };
    return_from_entry: { k: [Returning()] } => { k: [Unit()] };

    evaluate_value_return: { k: [ReturnValue(value), ..] } => {
        k: [ReturningValue(value), ..],
    } where value: Value;
    value_return_through_try: {
        k: [ReturningValue(value), LeaveTry(saved), ..], effect_frames: [_, remaining @ ..], locals: _,
    } => {
        k: [ReturningValue(value), ..], effect_frames: remaining, locals: saved,
    };
    value_return_from_routine: {
        k: [ReturningValue(value), FinishRoutine(saved), ..], locals: _,
    } => { k: [value, ..], locals: saved };
    value_return_from_handler: {
        k: [ReturningValue(value), FinishHandler(input, saved_locals, saved_frames), ..],
    } => { k: [value, FinishHandler(input, saved_locals, saved_frames), ..] };
    #[k::rule(owise)]
    skip_on_value_return: {
        k: [ReturningValue(value), _, ..],
    } => { k: [ReturningValue(value), ..] };
    value_return_from_entry: { k: [ReturningValue(value)] } => { k: [value] };

    observe_unhandled_effect: {
        k: [UnhandledEffect(), ..], outcome: "", effect_frames: _, yield_index, active_methods: _, storage,
    } => {
        outcome: "unhandled-effect", effect_frames: list::empty(), yield_index: 0,
        active_methods: 0, storage: map::empty(),
    };
}

#[k::equation]
#[k::requires(FitsUnsigned32(value))]
fn unsigned32_event_argument(
    value: Int,
    k::term![EventArgument(ParameterSyntax::Unsigned32(_), value)]: k::Term<string::String>,
) -> k::Term<string::String> {
    string::concat(":u32:", string::from_int(value))
}

k::rules! {
    for Machine;
    use Control::{Live, ResumeHandle, SelectScript};
    use Declaration::{MethodAbi, NamedTestedUnitScript, TerminalAbiYieldUtxo};
    use EffectControl::{FinishAbiUtxoScript, FinishRoutine, SelectAbiUtxoEntry};
    use Expression::ConstructHandle;
    use UnitValue::Unit;
    use UtxoValue::UtxoHandle;

    select_standalone_terminal_abi: {
        k: [MethodAbi(abi, method, TerminalAbiYieldUtxo(ty, constructor, abi, abi, method, body, entry)), ..],
        script_exports: _,
    } => {
        k: [SelectScript(MethodAbi(abi, method, TerminalAbiYieldUtxo(ty, constructor, abi, abi, method, body, entry))), ..],
        script_exports: EntryScriptCount(entry),
    };
    register_terminal_abi_yield: {
        k: [SelectScript(MethodAbi(abi, method, TerminalAbiYieldUtxo(ty, constructor, abi, abi, method, body, entry))), ..],
        tested_utxo: _, utxo_exports: _, utxo_method_exports: _,
    } => {
        k: [SelectAbiUtxoEntry(entry), ..],
        tested_utxo: TerminalAbiYieldUtxo(ty, constructor, abi, abi, method, body, entry),
        utxo_exports: 1, utxo_method_exports: 1,
    };

    #[k::requires(string::eq(ScriptEntryName(name), IdentifierText(entry)))]
    run_terminal_abi_yield_script: {
        k: [SelectAbiUtxoEntry(NamedTestedUnitScript(name, body, _)), ..], script_entry: entry,
    } => {
        k: [body, FinishAbiUtxoScript(), ..],
    };
    #[k::rule(owise)]
    run_terminal_abi_yield_test: {
        k: [SelectAbiUtxoEntry(entry), ..],
    } => { k: [SelectScript(entry), ..] };

    construct_terminal_abi_yield: {
        k: [ConstructHandle(ty, constructor), ..],
        tested_utxo: TerminalAbiYieldUtxo(ty, constructor, _, _, _, _, _),
        yield_index: _, active_methods: _,
    } => {
        k: [UtxoHandle(ty), ..], yield_index: 1, active_methods: 1,
    };
    call_terminal_abi_yield_method: {
        k: [ResumeHandle(UtxoHandle(ty), method), ..],
        tested_utxo: TerminalAbiYieldUtxo(ty, _, _, _, method, body, _), active_methods: 1, locals,
    } => {
        k: [body, FinishRoutine(locals), ..], locals: map::empty(),
    };

    finish_abi_script_with_suspended_utxo: {
        k: [Unit(), FinishAbiUtxoScript(), ..], active_methods: 1,
    } => { k: [Live(ConstructorBody::Return()), ..] };
    finish_abi_script_without_utxo: {
        k: [Unit(), FinishAbiUtxoScript(), ..], active_methods: 0,
    } => { k: [Unit(), ..] };
}
