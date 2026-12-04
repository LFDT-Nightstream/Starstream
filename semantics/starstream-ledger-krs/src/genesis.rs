//! Select imported coordination scripts and publish their ordered genesis outputs.

use crate::reference::ValidDigest;
use crate::snapshot::OutputSnapshot;
use k::builtin::{Bytes, KSequence, List, Map, list, map, string};

k::sorts! {
    GenesisCall;
    GenesisRequest: k::KItem;
    GenesisControl: k::KItem;
    GenesisReply;
    GenesisResult;
}

#[k::constructors(sort = GenesisCall, result = k::KResult)]
pub enum Call {
    #[k::syntax("genesisScript({contract}, {script}, {arguments})")]
    Script { contract: Bytes, script: string::String, arguments: List<string::String> },
}

#[k::constructors(sort = GenesisRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("startGenesis({network}, {admin}, {scripts})")]
    Start { network: string::String, admin: Bytes, scripts: List<GenesisCall> },
}

#[k::constructors(sort = GenesisControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#genesisInvoke({call}, {network}, {admin}, {rest})")]
    Invoke { call: GenesisCall, network: string::String, admin: Bytes, rest: List<GenesisCall> },
}

#[k::constructors(sort = GenesisReply, result = k::KResult)]
pub enum Reply {
    #[k::syntax("genesisCallReturned({call}, {outputs})")]
    Returned { call: GenesisCall, outputs: List<OutputSnapshot> },
    #[k::syntax("genesisCallFailed({call}, {reason})")]
    Failed { call: GenesisCall, reason: string::String },
}

#[k::constructors(sort = GenesisResult, result = k::KResult, internal)]
pub enum GenesisDecision {
    #[k::syntax("#genesisStarting")]
    Starting(),
    #[k::syntax("#genesisCallRequested({call}, {component})")]
    Requested { call: GenesisCall, component: Bytes },
    #[k::syntax("#genesisReady({network}, {admin}, {outputs})")]
    Ready { network: string::String, admin: Bytes, outputs: List<OutputSnapshot> },
    #[k::syntax("#genesisImportAbsent({digest})")]
    ImportAbsent { digest: Bytes },
    #[k::syntax("#genesisRejected({reason})")]
    Rejected { reason: string::String },
}

#[k::configuration]
pub struct Genesis {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub imported: Map<Bytes, Bytes>,
    #[k::cell]
    pub replies: List<GenesisReply>,
    #[k::cell]
    pub staged: List<OutputSnapshot>,
    #[k::cell]
    pub result: GenesisResult,
}

impl Genesis {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: GenesisRequest,
        #[k::config_var(name = "IMPORTED", default = map::empty())] imported: Map<Bytes, Bytes>,
        #[k::config_var(name = "REPLIES", default = [])] replies: List<GenesisReply>,
    ) -> Self {
        Self { k: k::k![request], imported, replies, staged: [], result: GenesisDecision::Starting() }
    }
}

k::rules! {
    for Genesis;

    finish_startup: {
        k: [Request::Start(network, admin, [])], staged, result: _,
    } => { k: [], staged: [], result: GenesisDecision::Ready(network, admin, staged) };

    #[k::requires(!ValidDigest(digest))]
    invalid_digest: {
        k: [Request::Start(_, _, [Call::Script(digest, _, _), _rest @ ..])], staged: _, result: _,
    } => { k: [], staged: [], result: GenesisDecision::Rejected("invalid-contract-digest") };

    #[k::requires(ValidDigest(digest) && !map::in_keys(digest, imported))]
    missing_import: {
        k: [Request::Start(_, _, [Call::Script(digest, _, _), _rest @ ..])], imported, staged: _, result: _,
    } => { k: [], staged: [], result: GenesisDecision::ImportAbsent(digest) };

    #[k::requires(ValidDigest(digest) && map::in_keys(digest, imported))]
    select_script: {
        k: [Request::Start(network, admin, [call @ Call::Script(digest, _, _), rest @ ..])],
        imported,
    } => { k: [Control::Invoke(call, network, admin, rest)] };

    #[k::requires(map::in_keys(digest, imported))]
    request_guest: {
        k: [Control::Invoke(call @ Call::Script(digest, _, _), _, _, _)],
        imported, replies: [], result: GenesisDecision::Starting(),
    } => { result: GenesisDecision::Requested(call, map::get(imported, digest)) };

    append_script_outputs: {
        k: [Control::Invoke(call, network, admin, rest)],
        replies: [Reply::Returned(call, outputs), later @ ..], staged, result: _,
    } => {
        k: [Request::Start(network, admin, rest)], replies: later, staged: list::concat(staged, outputs),
        result: GenesisDecision::Starting(),
    };

    stop_on_guest_failure: {
        k: [Control::Invoke(call, _, _, _)],
        replies: [Reply::Failed(call, reason), later @ ..], staged: _, result: _,
    } => { k: [], replies: later, staged: [], result: GenesisDecision::Rejected(reason) };

    #[k::rule(owise)]
    mismatched_guest_reply: {
        k: [Control::Invoke(_, _, _, _)],
        replies: [_, _later @ ..], staged: _, result: _,
    } => { k: [], staged: [], result: GenesisDecision::Rejected("genesis-reply-mismatch") };
}

#[k::end(finished)]
pub fn ready(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(GenesisDecision::Ready(_, _, _)), .. }: Genesis,
) {}

#[k::end(finished)]
pub fn guest_requested(
    k::cells! { result: k::configuration::Cell(GenesisDecision::Requested(_, _)), .. }: Genesis,
) {}

#[k::end(refused)]
pub fn import_absent(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(GenesisDecision::ImportAbsent(_)), .. }: Genesis,
) -> k::Term<string::String> {
    "contract-not-imported"
}

#[k::end(refused)]
pub fn genesis_rejected(
    reason: k::Term<string::String>,
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(GenesisDecision::Rejected(reason)), .. }: Genesis,
) -> k::Term<string::String> {
    reason
}
