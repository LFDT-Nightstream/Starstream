//! Run script invocations against the shared checked artifact.

use crate::guest::{Guest, Host, Resources};
use crate::host::{self, HostReply, ReplyId};
use crate::image::{Entries, Image, RuntimeValue, Script};
use crate::prepare::{ExecutionArtifact, Preparation, Prepare, PreparedImage};
use crate::reading::{ScriptReading, ValueReading};
use crate::runtime::{Environment, Step, Target};
use k::builtin::{Bool, List, list, map, string};

k::sorts! {
    Invocation;
    InterpreterControl: k::KItem;
}

#[k::constructors(sort = Invocation, result = k::KResult)]
pub enum Request {
    #[k::syntax("callScript({name}, {arguments})")]
    CallScript {
        name: string::String,
        arguments: List<RuntimeValue>,
    },
}

#[k::constructors(sort = InterpreterControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#prepareInterpretation({artifact}, {entry})")]
    Prepare { artifact: ExecutionArtifact, entry: string::String },
    #[k::syntax("#loadPreparedImage({image})")]
    Load { image: PreparedImage },
    #[k::syntax("#nextInvocation")]
    Next(),
}

#[k::configuration]
pub struct Interpret {
    #[k::cell(nested)]
    pub guest: Guest,
    #[k::cell]
    pub invocations: List<Invocation>,
    #[k::cell(name = "hostReplies")]
    pub host_replies: List<HostReply>,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub reason: string::String,
    #[k::cell]
    pub observations: List<string::String>,
}

impl Interpret {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] program: ExecutionArtifact,
        #[k::config_var(name = "ENTRY", default = "")] entry: string::String,
        #[k::config_var(name = "ACTIONS", default = [])] invocations: List<Invocation>,
        #[k::config_var(name = "HOST_REPLIES", default = [])] replies: List<HostReply>,
        #[k::config_var(name = "CHECK_OVERFLOWS", default = true)] check_overflows: Bool,
    ) -> Self {
        Self {
            guest: Guest {
                k: k::k![Control::Prepare(program, entry), Control::Next()],
                image: Image::Functions(Entries::End(), Entries::End(), Image::End()),
                checked: check_overflows,
                host: Host { host_status: host::Status::Idle(), next_request_id: 0 },
                resources: Resources { instances: map::empty(), next_identity: 0 },
            },
            invocations,
            host_replies: replies,
            outcome: "running",
            reason: "",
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
        k: [Control::Load(Preparation::Ready(prepared)), ..], image: _,
    } => { k: [..], image: prepared };
    refuse_input: {
        k: [Control::Load(Preparation::Refused(error)), ..], outcome: _, reason: _,
    } => { k: [], outcome: "refused", reason: error };
    invoke_script: {
        k: [Control::Next()], image,
        invocations: [Request::CallScript(name, arguments), rest @ ..],
    } => {
        k: [Step::Execute(Target::Script(name), Script(image, name),
            Environment::Activation(arguments, map::empty())), Control::Next()],
        invocations: rest,
    };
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
        host_replies: [reply, ..], outcome: "running", reason: _,
    } => { outcome: "refused", reason: "host-reply-id-mismatch" };
    park_host_request: {
        k: [host::Control::Await(_, _, _, _), ..],
        host_status: host::Status::Waiting(_), host_replies: [], outcome: "running",
    } => { outcome: "awaiting-host" };
    finish_invocations: {
        k: [Control::Next()], invocations: [], outcome: _,
    } => { k: [], outcome: "completed" };
    finish_trap: {
        k: [Step::Trapped(), Control::Next()], outcome: _,
    } => { k: [], outcome: "trap" };
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed") || string::eq(outcome, "trap") || string::eq(outcome, "awaiting-host"))]
pub fn finished(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: Interpret,
) {}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "refused"))]
pub fn refused(
    outcome: k::Term<string::String>,
    reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: Interpret,
) -> k::Term<string::String> {
    reason
}
