//! Run scripts and embedded tests against the shared checked artifact.

use crate::embedding::{HostTerminalCheckpoint, HostTerminalReading};
use crate::guest::{Guest, Host, Resources, Trace};
use crate::host::{self, HostReply, HostRequest, ReplyId};
use crate::image::{
    Entries, ExportDeclaration, HasDeclaration, HasExport, HasHostMember, Image, LinkedDeclaration,
    LinkedEntry, LookupDeclaration, RuntimeValue, ValueType,
};
use crate::lower_utxo::MethodNames;
use crate::prepare::{ExecutionArtifact, Preparation, Prepare, PreparedImage};
use crate::reading::{ReadableResult, ScriptReading, ValueReading};
use crate::runtime::invocation::ValidInvocation;
use crate::runtime::observation::{Event, InstanceEvent};
use crate::runtime::snapshot::{
    Hydrate, HydratedInput, Hydration, Input, Loaded, NextIdentity, ResourceOutcome, ResourceViews,
};
use crate::runtime::token::body::{
    BurnFrom, Frame as TokenBodyFrame, MintFrom, ValidBurnArguments,
};
use crate::runtime::token::{self, LoadedToken, ValidDeclaredTokenInput, ValidTokenInput};
use crate::runtime::utxo::{Frame, Lifecycle, Resource};
use crate::runtime::{Environment, Step, Target};
use k::builtin::{Bool, Int, List, Map, Set, list, map, set, string};
use starstream_typed_ast::call::{DeclId, DeclKind, DeclarationId};

k::sorts! {
    Invocation;
    GuestOutcome;
    InterpreterControl: k::KItem;
}

#[k::constructors(sort = Invocation, result = k::KResult)]
pub enum Request {
    #[k::syntax("callScript({name}, {arguments})")]
    CallScript {
        name: string::String,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("callExport({name}, {arguments})")]
    CallExport {
        name: string::String,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("constructResource({target}, {arguments})")]
    ConstructResource {
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("callResourceMethod({handle}, {target}, {arguments})")]
    CallResourceMethod {
        handle: Int,
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("restoreTerminalResource({handle}, {checkpoint})")]
    RestoreTerminalResource {
        handle: Int,
        checkpoint: HostTerminalCheckpoint,
    },
    #[k::syntax("mintToken({target}, {arguments})")]
    MintToken {
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("burnToken({id}, {target}, {arguments})")]
    BurnToken {
        id: Int,
        target: DeclarationId,
        arguments: List<RuntimeValue>,
    },
    /// The index counts test declarations in source order within the checked module.
    #[k::syntax("runTest({module}, {index})")]
    RunTest { module: string::String, index: Int },
}

#[k::constructors(sort = GuestOutcome, result = k::KResult, internal)]
pub enum Outcome {
    #[k::syntax("#guestPending")]
    Pending(),
    #[k::syntax("#guestReturned({ty}, {value}, {resources})")]
    Returned {
        ty: ValueType,
        value: RuntimeValue,
        resources: Map<Int, ResourceOutcome>,
    },
    #[k::syntax("#guestTrapped({kind})")]
    Trapped { kind: string::String },
    #[k::syntax("#guestAwaiting({request})")]
    Awaiting { request: HostRequest },
    #[k::syntax("#guestRefused({reason})")]
    Refused { reason: string::String },
}

#[k::constructors(sort = InterpreterControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#prepareInterpretation({artifact}, {entry})")]
    Prepare {
        artifact: ExecutionArtifact,
        entry: string::String,
    },
    #[k::syntax("#loadPreparedImage({image})")]
    Load { image: PreparedImage },
    #[k::syntax("#nextHydratedInput")]
    HydrateNext(),
    #[k::syntax("#acceptHydratedInput({id}, {hydration})")]
    HydrateInput { id: Int, hydration: Hydration },
    #[k::syntax("#loadTokenInputs({inputs})")]
    LoadTokens { inputs: List<LoadedToken> },
    #[k::syntax("#invokeCheckedExport({declaration}, {entry}, {arguments})")]
    Invoke {
        declaration: DeclarationId,
        entry: LinkedDeclaration,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#invokeCheckedScript({name}, {entry}, {arguments})")]
    InvokeScript {
        name: string::String,
        entry: LinkedDeclaration,
        arguments: List<RuntimeValue>,
    },
    #[k::syntax("#nextInvocation")]
    Next(),
}

#[k::configuration]
pub struct Interpret {
    #[k::cell(nested)]
    pub guest: Guest,
    #[k::cell(name = "hydratedInputs")]
    pub hydrated_inputs: List<HydratedInput>,
    #[k::cell]
    pub invocations: List<Invocation>,
    #[k::cell(name = "hostReplies")]
    pub host_replies: List<HostReply>,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub reason: string::String,
    #[k::cell(name = "guestOutcome")]
    pub guest_outcome: GuestOutcome,
    #[k::cell(name = "resourceCallResults")]
    pub resource_call_results: List<GuestOutcome>,
    #[k::cell(name = "hostModules")]
    pub host_modules: Set<string::String>,
    #[k::cell(name = "retainedHostHandles")]
    pub retained_host_handles: Set<Int>,
    #[k::cell(name = "hostTerminalReadings")]
    pub host_terminal_readings: List<HostTerminalReading>,
    #[k::cell]
    pub observations: List<string::String>,
}

impl Interpret {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] program: ExecutionArtifact,
        #[k::config_var(name = "ENTRY", default = "")] entry: string::String,
        #[k::config_var(name = "ACTIONS", default = [])] invocations: List<Invocation>,
        #[k::config_var(name = "HYDRATED", default = [])] hydrated: List<HydratedInput>,
        #[k::config_var(name = "TOKEN_INPUTS", default = [])] token_inputs: List<LoadedToken>,
        #[k::config_var(name = "HOST_REPLIES", default = [])] replies: List<HostReply>,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] check_overflows: Bool,
    ) -> Self {
        Self {
            guest: Guest {
                k: k::k![
                    Control::Prepare(program, entry),
                    Control::HydrateNext(),
                    Control::LoadTokens(token_inputs),
                    Control::Next()
                ],
                image: Image::Functions(Entries::End(), Entries::End(), Image::End()),
                checked: check_overflows,
                effect_scopes: [],
                live_places: map::empty(),
                next_place: 0,
                host: Host {
                    host_status: host::Status::Idle(),
                    next_request_id: 0,
                },
                resources: Resources {
                    instances: map::empty(),
                    next_identity: 0,
                    tokens: map::empty(),
                    next_token_index: 0,
                },
                trace: Trace {
                    next_call_instance: 0,
                    instance_events: [],
                    application_events: [],
                },
            },
            hydrated_inputs: hydrated,
            invocations,
            host_replies: replies,
            outcome: "running",
            reason: "",
            guest_outcome: Outcome::Pending(),
            resource_call_results: [],
            host_modules: set::empty(),
            retained_host_handles: set::empty(),
            host_terminal_readings: [],
            observations: [],
        }
    }
}

k::rules! {
    for Interpret;

    prepare_artifact: {
        k: [Control::Prepare(artifact, entry), ..],
    } => { k: [Control::Load(Prepare(artifact, entry)), ..] };
    load_image: {
        k: [Control::Load(Preparation::Ready(prepared, owned)), ..], image: _, host_modules: _,
    } => { k: [..], image: prepared, host_modules: owned };
    refuse_input: {
        k: [Control::Load(Preparation::Refused(error)), Control::HydrateNext(), Control::LoadTokens(_), Control::Next()],
        outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: error, guest_outcome: Outcome::Refused(error) };
    finish_hydration: {
        k: [Control::HydrateNext(), ..], hydrated_inputs: [],
    } => { k: [..] };
    hydrate_snapshot: {
        k: [Control::HydrateNext(), ..], hydrated_inputs: [Input::Snapshot(id, resource, point, fields, args, locals), rest @ ..],
        image,
    } => {
        k: [Control::HydrateInput(id, Hydrate(image, Input::Snapshot(id, resource, point, fields, args, locals))),
            Control::HydrateNext(), ..], hydrated_inputs: rest,
    };
    #[k::requires(AvailableHandle(id, instances))]
    install_hydrated_snapshot: {
        k: [Control::HydrateInput(id, Loaded::Valid(Resource::LinkedInstance(resource, storage,
            Lifecycle::Suspended(Frame::Continuation(point, methods, body, activation))))), ..],
        instances, next_identity: current, instance_events,
    } => {
        k: [..],
        instances: map::update(instances, id, Resource::LinkedInstance(resource, storage,
            Lifecycle::Suspended(Frame::Continuation(point, methods, body, activation)))),
        next_identity: NextIdentity(current, id),
        instance_events: list::concat(instance_events, list::item(Event::Load(id, resource, storage, MethodNames(methods)))),
    };
    #[k::requires(!AvailableHandle(id, instances))]
    refuse_duplicate_snapshot_handle: {
        k: [Control::HydrateInput(id, Loaded::Valid(_)), Control::HydrateNext(), Control::LoadTokens(_), Control::Next()],
        instances, outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-snapshot-handle",
        guest_outcome: Outcome::Refused("invalid-snapshot-handle"),
    };
    refuse_hydration: {
        k: [Control::HydrateInput(_, Loaded::Invalid(error)), Control::HydrateNext(), Control::LoadTokens(_), Control::Next()],
        outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: error, guest_outcome: Outcome::Refused(error) };
    finish_token_load: {
        k: [Control::LoadTokens([]), ..],
    } => { k: [..] };
    #[k::requires(ValidTokenInput(id, interface, owner, tokens, instances))]
    load_token: {
        k: [Control::LoadTokens([token::Input::Token(id, interface, storage, owner, callbacks), rest @ ..]), ..],
        tokens, next_token_index: index, instances, instance_events,
    } => {
        k: [Control::LoadTokens(rest), ..],
        tokens: map::update(tokens, id, token::State::Token(index, interface, storage, owner, callbacks)),
        next_token_index: index + 1,
        instance_events: list::concat(instance_events, list::item(Event::TokenLoaded(id, index, interface, storage, owner))),
    };
    #[k::requires(!ValidTokenInput(id, interface, owner, tokens, instances))]
    refuse_token_input: {
        k: [Control::LoadTokens([token::Input::Token(id, interface, _, owner, _), ..]), Control::Next()],
        tokens, instances, outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-token-input", guest_outcome: Outcome::Refused("invalid-token-input"),
    };
    #[k::requires(ValidDeclaredTokenInput(image, id, declaration, storage, owner, tokens, instances))]
    load_declared_token: {
        k: [Control::LoadTokens([token::Input::Declared(id, declaration, storage, owner), rest @ ..]), ..],
        image, tokens, next_token_index: index, instances, instance_events,
    } => {
        k: [Control::LoadTokens(rest), ..],
        tokens: map::update(tokens, id, token::State::Declared(index, declaration, storage, owner)),
        next_token_index: index + 1,
        instance_events: list::concat(instance_events, list::item(Event::DeclaredTokenLoaded(id, index, declaration, storage, owner))),
    };
    #[k::requires(!ValidDeclaredTokenInput(image, id, declaration, storage, owner, tokens, instances))]
    refuse_declared_token_input: {
        k: [Control::LoadTokens([token::Input::Declared(id, declaration, storage, owner), ..]), Control::Next()],
        image, tokens, instances, outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-token-input", guest_outcome: Outcome::Refused("invalid-token-input"),
    };
    #[k::requires(HasExport(image, name))]
    prepare_script: {
        k: [Control::Next()], image,
        invocations: [Request::CallScript(name, arguments), rest @ ..],
    } => {
        k: [Control::InvokeScript(name, LookupDeclaration(image, ExportDeclaration(image, name)), arguments), Control::Next()],
        invocations: rest,
    };
    #[k::requires(!HasExport(image, name))]
    refuse_missing_script: {
        k: [Control::Next()], image,
        invocations: [Request::CallScript(name, _), ..], outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: "unknown-export", guest_outcome: Outcome::Refused("unknown-export") };
    #[k::requires(ValidInvocation(LinkedEntry::Code(parameters, body), arguments, instances, tokens))]
    invoke_script: {
        k: [Control::InvokeScript(name, LinkedEntry::Code(parameters, body), arguments), ..], instances, tokens,
    } => {
        k: [Step::Execute(Target::Script(name), body, Environment::Activation(arguments, map::empty())), ..],
    };
    #[k::requires(!ValidInvocation(entry, arguments, instances, tokens))]
    refuse_invalid_script: {
        k: [Control::InvokeScript(_, entry, arguments), Control::Next()], instances, tokens, outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: "invalid-export-arguments", guest_outcome: Outcome::Refused("invalid-export-arguments") };
    #[k::requires(HasExport(image, name))]
    prepare_export_call: {
        k: [Control::Next()], image,
        invocations: [Request::CallExport(name, arguments), rest @ ..],
    } => {
        k: [Control::Invoke(ExportDeclaration(image, name),
            LookupDeclaration(image, ExportDeclaration(image, name)), arguments), Control::Next()],
        invocations: rest,
    };
    #[k::requires(!HasExport(image, name))]
    refuse_missing_export: {
        k: [Control::Next()], image,
        invocations: [Request::CallExport(name, _), ..], outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: "unknown-export", guest_outcome: Outcome::Refused("unknown-export") };
    #[k::requires(HasHostMember(image, host_modules, target, DeclKind::TokenMint()))]
    resolve_host_token_mint: {
        k: [Control::Next()], image, host_modules,
        invocations: [Request::MintToken(target, arguments), rest @ ..],
    } => {
        k: [TokenBodyFrame::Mint(MintFrom::Host(), target, LookupDeclaration(image, target), arguments), Control::Next()],
        invocations: rest,
    };
    #[k::requires(!HasHostMember(image, host_modules, target, DeclKind::TokenMint()))]
    refuse_missing_host_token_mint: {
        k: [Control::Next()], image, host_modules,
        invocations: [Request::MintToken(target, _), ..], outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "unknown-host-token-mint",
        guest_outcome: Outcome::Refused("unknown-host-token-mint"),
    };
    #[k::requires(!ValidInvocation(LinkedEntry::Code(parameters, body), arguments, instances, tokens))]
    refuse_invalid_host_token_mint_arguments: {
        k: [TokenBodyFrame::Mint(MintFrom::Host(), _, LinkedEntry::TokenMember(_, parameters, body), arguments),
            Control::Next()],
        instances, tokens, outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-host-token-mint-arguments",
        guest_outcome: Outcome::Refused("invalid-host-token-mint-arguments"),
    };
    invoke_host_token_burn: {
        k: [Control::Next()], invocations: [Request::BurnToken(id, target, arguments), rest @ ..],
    } => { k: [token::Control::BurnFromHost(id, target, arguments), Control::Next()], invocations: rest };
    #[k::requires(!ValidBurnArguments(parameters, body, arguments, instances, tokens))]
    refuse_invalid_host_token_burn_arguments: {
        k: [TokenBodyFrame::Burn(BurnFrom::Host(), _, LinkedEntry::TokenMember(_, parameters, body), _, _, arguments, true),
            Control::Next()],
        instances, tokens, outcome: _, reason: _, guest_outcome: _,
    } => {
        k: [], outcome: "refused", reason: "invalid-host-token-burn-arguments",
        guest_outcome: Outcome::Refused("invalid-host-token-burn-arguments"),
    };
    #[k::requires(HasDeclaration(image, DeclId::EmbeddedTest(module, index)))]
    prepare_test: {
        k: [Control::Next()], image,
        invocations: [Request::RunTest(module, index), rest @ ..],
    } => {
        k: [Control::Invoke(DeclId::EmbeddedTest(module, index),
            LookupDeclaration(image, DeclId::EmbeddedTest(module, index)), []), Control::Next()],
        invocations: rest,
    };
    #[k::requires(!HasDeclaration(image, DeclId::EmbeddedTest(module, index)))]
    refuse_missing_test: {
        k: [Control::Next()], image,
        invocations: [Request::RunTest(module, index), ..], outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: "unknown-test", guest_outcome: Outcome::Refused("unknown-test") };
    #[k::requires(ValidInvocation(LinkedEntry::Code(parameters, body), arguments, instances, tokens))]
    invoke_selected_export: {
        k: [Control::Invoke(declaration, LinkedEntry::Code(parameters, body), arguments), ..],
        next_call_instance: id, instances, tokens, instance_events,
    } => {
        k: [Step::Execute(Target::Coordinator(id, declaration), body, Environment::Activation(arguments, map::empty())), ..],
        next_call_instance: id + 1,
        instance_events: list::concat(instance_events, list::item(Event::Enter(Target::Coordinator(id, declaration), declaration, arguments))),
    };
    #[k::requires(!ValidInvocation(entry, arguments, instances, tokens))]
    refuse_invalid_invocation: {
        k: [Control::Invoke(_, entry, arguments), Control::Next()], instances, tokens, outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: "invalid-export-arguments", guest_outcome: Outcome::Refused("invalid-export-arguments") };
    observe_export_result: {
        k: [Step::Returned(Target::Coordinator(id, declaration), ty, value), Control::Next()],
        instances, next_identity, instance_events, guest_outcome: _,
    } => {
        k: [Control::Next()],
        guest_outcome: Outcome::Returned(ty, value, ResourceViews(instances, next_identity)),
        instance_events: list::concat(instance_events, list::item(Event::Return(Target::Coordinator(id, declaration), ty, value))),
    };
    observe_host_token_result: {
        k: [Step::Returned(Target::Token(_), ty, value), Control::Next()], instances, next_identity, guest_outcome: _,
    } => {
        k: [Control::Next()], guest_outcome: Outcome::Returned(ty, value, ResourceViews(instances, next_identity)),
    };
    #[k::requires(!ReadableResult(ty))]
    refuse_unreadable_script_result: {
        k: [Step::Returned(Target::Script(_), ty, _), Control::Next()], outcome: _, reason: _, guest_outcome: _,
    } => { k: [], outcome: "refused", reason: "unsupported-script-result", guest_outcome: Outcome::Refused("unsupported-script-result") };
    #[k::requires(ReadableResult(ty))]
    observe_script_result: {
        k: [Step::Returned(Target::Script(name), ty, value), Control::Next()], observations,
    } => {
        k: [Control::Next()],
        observations: list::concat(observations, list::item(ScriptReading(name, ValueReading(ty, value)))),
    };
    #[k::requires(id == ReplyId(reply))]
    deliver_reply: {
        k: [host::Control::Await(_, _, _, _), ..],
        host_status: host::Status::Waiting(host::Request::Call(id, function, arguments, result)),
        host_replies: [reply, rest @ ..],
    } => {
        host_status: host::Status::Answered(host::Request::Call(id, function, arguments, result), reply),
        host_replies: rest,
    };
    #[k::requires(id != ReplyId(reply))]
    refuse_mismatched_reply: {
        k: [host::Control::Await(_, _, _, _), ..],
        host_status: host::Status::Waiting(host::Request::Call(id, _, _, _)),
        host_replies: [reply, ..], outcome: "running", reason: _, guest_outcome: _,
    } => { outcome: "refused", reason: "host-reply-id-mismatch", guest_outcome: Outcome::Refused("host-reply-id-mismatch") };
    park_host_request: {
        k: [host::Control::Await(_, _, _, _), ..],
        host_status: host::Status::Waiting(request), host_replies: [], outcome: "running", guest_outcome: _,
    } => { outcome: "awaiting-host", guest_outcome: Outcome::Awaiting(request) };
    finish_invocations: {
        k: [Control::Next()], invocations: [], outcome: _,
    } => { k: [], outcome: "completed" };
    finish_trap: {
        k: [Step::Trapped(), Control::Next()], outcome: _, guest_outcome: _, instance_events,
    } => { k: [], outcome: "trap", guest_outcome: Outcome::Trapped(LastTrap(instance_events)) };
}

#[k::function(total, internal)]
pub fn AvailableHandle(
    id: k::Term<Int>,
    instances: k::Term<Map<Int, crate::runtime::utxo::Instance>>,
) -> k::Term<Bool> {
    id >= 0 && !map::in_keys(id, instances)
}

#[k::function(
    total,
    underspecified = "LastTrap only reads the trap event appended by record_trap",
    internal
)]
pub fn TrapKind(event: k::Term<InstanceEvent>) -> k::Term<string::String>;

k::equations! {
    for TrapKind;
    trap_kind: (Event::Trap(_, kind)) => kind;
}

#[k::function(partial, internal)]
pub fn LastTrap(events: k::Term<List<InstanceEvent>>) -> k::Term<string::String> {
    TrapKind(list::get(events, list::size(events) - 1))
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed") || string::eq(outcome, "trap") || string::eq(outcome, "awaiting-host"))]
pub fn finished(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: Interpret,
) {
}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "refused"))]
pub fn refused(
    outcome: k::Term<string::String>,
    reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: Interpret,
) -> k::Term<string::String> {
    reason
}
