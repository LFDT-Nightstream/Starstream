//! Read published transactions, output snapshots, and contract interfaces.

use crate::component::{Published, PublishedComponent};
use crate::live::{LiveOutput, TokenId, TokenRef};
use crate::lookup::{OutputView, ResolveLiveOutput, ResolveOutput};
use crate::reference::{ValidDigest, ValidIndex};
use crate::rpc_interface::{Public, RpcInstance};
use crate::snapshot::Output;
use crate::transaction::PublishedTransaction;
use crate::{OutputRef, Read, ReadRequest, ReadResult, Result};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, list, map, string};

#[k::constructors(sort = ReadRequest, result = k::KResult)]
pub enum RpcLookup {
    #[k::syntax("getRpcInterface({reference})")]
    GetRpcInterface { reference: OutputRef },
}

#[k::constructors(sort = ReadRequest, result = k::KResult)]
pub enum TokenLookup {
    #[k::syntax("getTokenCoroutine({token})")]
    GetCoroutine { token: TokenRef },
}

#[k::constructors(sort = ReadResult, result = k::KResult, internal)]
pub enum TokenLookupResult {
    #[k::syntax("#resolvedCoroutine({coroutine})")]
    Coroutine { coroutine: OutputRef },
}

#[k::constructors(sort = ReadResult, result = k::KResult, internal)]
pub enum RpcLookupResult {
    #[k::syntax("#resolvedRpcInterface({interface})")]
    RpcInterface { interface: RpcInstance },
    #[k::syntax("#missingRpcInterface({instance})")]
    MissingRpcInterface { instance: string::String },
}

#[k::configuration]
pub struct LedgerRead {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub transactions: Map<Bytes, PublishedTransaction>,
    #[k::cell]
    pub live: Map<OutputRef, LiveOutput>,
    #[k::cell]
    pub tokens: Map<TokenRef, OutputRef>,
    #[k::cell]
    pub contracts: Map<Bytes, PublishedComponent>,
    #[k::cell]
    pub result: ReadResult,
}

impl LedgerRead {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: ReadRequest,
        #[k::config_var(name = "TRANSACTIONS", default = map::empty())] transactions: Map<Bytes, PublishedTransaction>,
        #[k::config_var(name = "LIVE", default = map::empty())] live: Map<OutputRef, LiveOutput>,
        #[k::config_var(name = "TOKENS", default = map::empty())] tokens: Map<TokenRef, OutputRef>,
        #[k::config_var(name = "CONTRACTS", default = map::empty())] contracts: Map<Bytes, PublishedComponent>,
    ) -> Self {
        Self { k: k::k![request], transactions, live, tokens, contracts, result: Result::Pending() }
    }
}

#[k::function(total)]
fn ValidTokenId(transaction: k::Term<Bytes>, index: k::Term<Int>) -> k::Term<Bool> {
    ValidDigest(transaction) && ValidIndex(index)
}

#[k::function(total)]
fn ComponentBytes(component: k::Term<PublishedComponent>) -> k::Term<Bytes>;

k::equations! {
    for ComponentBytes;
    stored_bytes: (Published::Contract(component, _)) => component;
}

#[k::function(partial)]
fn ResolveRpcInterface(
    output: k::Term<ReadResult>,
    contracts: k::Term<Map<Bytes, PublishedComponent>>,
) -> k::Term<ReadResult>;

#[k::function(partial)]
fn RpcForInstance(
    component: k::Term<PublishedComponent>,
    instance: k::Term<string::String>,
) -> k::Term<ReadResult>;

#[k::function(partial)]
fn FindRpcInterface(
    interfaces: k::Term<List<RpcInstance>>,
    instance: k::Term<string::String>,
) -> k::Term<ReadResult>;

#[k::function(partial)]
fn SelectRpcInterface(
    interface: k::Term<RpcInstance>,
    rest: k::Term<List<RpcInstance>>,
    instance: k::Term<string::String>,
) -> k::Term<ReadResult>;

k::equations! {
    for ResolveRpcInterface;
    #[k::requires(map::in_keys(digest, contracts))]
    registered_contract: (Result::Output(Output::Snapshot(digest, instance, _, _, _, _, _)), contracts) =>
        RpcForInstance(map::get(contracts, digest), instance);
    #[k::requires(!map::in_keys(digest, contracts))]
    missing_contract: (Result::Output(Output::Snapshot(digest, _, _, _, _, _, _)), contracts) =>
        Result::Rejected("contract-not-found");
    unavailable_output: (Result::Rejected(reason), _) => Result::Rejected(reason);
}

k::equations! {
    for RpcForInstance;
    installed_interfaces: (Published::Contract(_, interfaces), instance) => FindRpcInterface(interfaces, instance);
}

k::equations! {
    for FindRpcInterface;
    #[k::requires(list::size(interfaces) == 0)]
    missing_instance: (interfaces, instance) => RpcLookupResult::MissingRpcInterface(instance);
    #[k::requires(list::size(interfaces) > 0)]
    next_instance: (interfaces, instance) =>
        SelectRpcInterface(list::get(interfaces, 0), list::range(interfaces, 1, 0), instance);
}

k::equations! {
    for SelectRpcInterface;
    #[k::requires(string::eq(name, instance))]
    matching_instance: (Public::Instance(name, methods), _, instance) =>
        RpcLookupResult::RpcInterface(Public::Instance(name, methods));
    #[k::requires(!string::eq(name, instance))]
    different_instance: (Public::Instance(name, _), rest, instance) => FindRpcInterface(rest, instance);
}

k::rules! {
    for LedgerRead;

    lookup_output: {
        k: [Read::GetInput(reference)], transactions, result: _,
    } => { k: [], result: ResolveOutput(reference, OutputView::Transactions(transactions)) };

    lookup_rpc_interface: {
        k: [RpcLookup::GetRpcInterface(reference)], live, contracts, result: _,
    } => {
        k: [], result: ResolveRpcInterface(ResolveLiveOutput(reference, live), contracts),
    };

    #[k::requires(ValidDigest(digest) && map::in_keys(digest, transactions))]
    lookup_transaction: {
        k: [Read::GetTransaction(digest)], transactions, result: _,
    } => { k: [], result: Result::Published(map::get(transactions, digest)) };

    #[k::requires(ValidDigest(digest) && !map::in_keys(digest, transactions))]
    absent_transaction: {
        k: [Read::GetTransaction(digest)], transactions, result: _,
    } => { k: [], result: Result::Rejected("transaction-not-found") };

    #[k::requires(!ValidDigest(digest))]
    malformed_transaction: {
        k: [Read::GetTransaction(digest)], result: _,
    } => { k: [], result: Result::Rejected("invalid-transaction-digest") };

    #[k::requires(ValidTokenId(transaction, index) && map::in_keys(token, tokens))]
    lookup_token_coroutine: {
        k: [TokenLookup::GetCoroutine(token @ TokenId::Id(transaction, index))], tokens, result: _,
    } => { k: [], result: TokenLookupResult::Coroutine(map::get(tokens, token)) };

    #[k::requires(ValidTokenId(transaction, index) && !map::in_keys(token, tokens))]
    absent_token: {
        k: [TokenLookup::GetCoroutine(token @ TokenId::Id(transaction, index))], tokens, result: _,
    } => { k: [], result: Result::Rejected("token-not-found") };

    #[k::requires(!ValidTokenId(transaction, index))]
    malformed_token: {
        k: [TokenLookup::GetCoroutine(TokenId::Id(transaction, index))], result: _,
    } => { k: [], result: Result::Rejected("invalid-token") };

    #[k::requires(ValidDigest(digest) && map::in_keys(digest, contracts))]
    lookup_contract: {
        k: [Read::GetContract(digest)], contracts, result: _,
    } => { k: [], result: Result::Component(ComponentBytes(map::get(contracts, digest))) };

    #[k::requires(ValidDigest(digest) && !map::in_keys(digest, contracts))]
    absent_contract: {
        k: [Read::GetContract(digest)], contracts, result: _,
    } => { k: [], result: Result::Rejected("contract-not-found") };

    #[k::requires(!ValidDigest(digest))]
    malformed_contract: {
        k: [Read::GetContract(digest)], result: _,
    } => { k: [], result: Result::Rejected("invalid-contract-digest") };
}

#[k::end(finished)]
pub fn found_output(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Result::Output(_)), .. }: LedgerRead,
) {}

#[k::end(finished)]
pub fn found_transaction(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Result::Published(_)), .. }: LedgerRead,
) {}

#[k::end(finished)]
pub fn found_contract(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Result::Component(_)), .. }: LedgerRead,
) {}

#[k::end(finished)]
pub fn found_token_coroutine(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(TokenLookupResult::Coroutine(_)), .. }: LedgerRead,
) {}

#[k::end(finished)]
pub fn found_rpc_interface(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(RpcLookupResult::RpcInterface(_)), .. }: LedgerRead,
) {}

#[k::end(refused)]
pub fn rpc_instance_rejected(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(RpcLookupResult::MissingRpcInterface(_)), .. }: LedgerRead,
) -> k::Term<string::String> {
    "utxo-instance-not-found"
}

#[k::end(refused)]
pub fn read_rejected(
    reason: k::Term<string::String>,
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Result::Rejected(reason)), .. }: LedgerRead,
) -> k::Term<string::String> {
    reason
}
