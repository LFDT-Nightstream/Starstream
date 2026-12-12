//! Publish a validated component using the authenticated publisher’s account.

use crate::account::{Account, AccountQuantity, LedgerAccount};
use crate::block::{Action, LedgerAction};
use crate::component::{Published, PublishedComponent};
use crate::reference::ValidDigest;
use crate::rpc_interface::{InterfaceResult, Policy, RpcInstance};
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, list, map};

k::sorts! { PublicationRequest: k::KItem; PublicationResult; PublicationControl: k::KItem; }

#[k::constructors(sort = PublicationRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("publishComponent({digest}, {component}, {rpc}, {nonce}, {fee})")]
    Publish { digest: Bytes, component: Bytes, rpc: InterfaceResult, nonce: Int, fee: Int },
}

#[k::constructors(sort = PublicationResult, result = k::KResult, internal)]
pub enum Decision {
    #[k::syntax("#publicationPending")]
    Pending(),
    #[k::syntax("#publicationStored({digest})")]
    Stored { digest: Bytes },
    #[k::syntax("#publicationRpcRejected({policy})")]
    RpcRejected { policy: InterfaceResult },
    #[k::syntax("#publicationDuplicate({digest})")]
    Duplicate { digest: Bytes },
    #[k::syntax("#publicationAccountNotFound({publisher})")]
    AccountNotFound { publisher: Bytes },
    #[k::syntax("#publicationNonceTooLow({previous}, {requested})")]
    NonceTooLow { previous: Int, requested: Int },
    #[k::syntax("#publicationInsufficientBalance({required}, {available})")]
    InsufficientBalance { required: Int, available: Int },
    #[k::syntax("#publicationInvalidInput")]
    InvalidInput(),
}

#[k::constructors(sort = PublicationControl, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#fundedPublication({digest}, {component}, {interfaces}, {publisher}, {account}, {requested}, {fee})")]
    Funded {
        digest: Bytes, component: Bytes, interfaces: List<RpcInstance>, publisher: Bytes,
        account: LedgerAccount, requested: Int, fee: Int,
    },
}

#[k::configuration]
pub struct Publication {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub contracts: Map<Bytes, PublishedComponent>,
    #[k::cell]
    pub publisher: Bytes,
    #[k::cell]
    pub accounts: Map<Bytes, LedgerAccount>,
    #[k::cell]
    pub blocks: List<LedgerAction>,
    #[k::cell]
    pub result: PublicationResult,
}

impl Publication {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: PublicationRequest,
        #[k::config_var(name = "CONTRACTS", default = map::empty())] contracts: Map<Bytes, PublishedComponent>,
        #[k::config_var(name = "PUBLISHER")] publisher: Bytes,
        #[k::config_var(name = "ACCOUNTS", default = map::empty())] accounts: Map<Bytes, LedgerAccount>,
        #[k::config_var(name = "BLOCKS", default = [])] blocks: List<LedgerAction>,
    ) -> Self {
        Self { k: k::k![request], contracts, publisher, accounts, blocks, result: Decision::Pending() }
    }
}

#[k::function(total, internal)]
pub fn PublicationInput(digest: k::Term<Bytes>, nonce: k::Term<Int>, fee: k::Term<Int>) -> k::Term<Bool> {
    ValidDigest(digest) && AccountQuantity(nonce) && AccountQuantity(fee)
}

k::rules! {
    for Publication;

    #[k::requires(!PublicationInput(digest, requested, fee))]
    malformed_publication_input: {
        k: [Request::Publish(digest, _, _, requested, fee)], result: _,
    } => { k: [], result: Decision::InvalidInput() };

    #[k::requires(PublicationInput(digest, requested, fee))]
    pending_policy_input: {
        k: [Request::Publish(digest, _, Policy::Pending(), requested, fee)], result: _,
    } => { k: [], result: Decision::InvalidInput() };

    #[k::requires(PublicationInput(digest, requested, fee))]
    reject_unsupported_parameter: {
        k: [Request::Publish(digest, _, Policy::UnsupportedParameter(instance, method, parameter), requested, fee)], result: _,
    } => { k: [], result: Decision::RpcRejected(Policy::UnsupportedParameter(instance, method, parameter)) };

    #[k::requires(PublicationInput(digest, requested, fee))]
    reject_unsupported_result: {
        k: [Request::Publish(digest, _, Policy::UnsupportedResult(instance, method), requested, fee)], result: _,
    } => { k: [], result: Decision::RpcRejected(Policy::UnsupportedResult(instance, method)) };

    #[k::requires(PublicationInput(digest, requested, fee))]
    reject_asynchronous: {
        k: [Request::Publish(digest, _, Policy::Asynchronous(instance, method), requested, fee)], result: _,
    } => { k: [], result: Decision::RpcRejected(Policy::Asynchronous(instance, method)) };

    #[k::requires(PublicationInput(digest, requested, fee) && map::in_keys(digest, contracts))]
    already_published: {
        k: [Request::Publish(digest, _, Policy::Derived(_), requested, fee)], contracts, result: _,
    } => { k: [], result: Decision::Duplicate(digest) };

    #[k::requires(PublicationInput(digest, requested, fee) && !map::in_keys(digest, contracts) && !map::in_keys(publisher, accounts))]
    refuse_missing_account: {
        k: [Request::Publish(digest, _, Policy::Derived(_), requested, fee)], contracts, publisher, accounts, result: _,
    } => { k: [], result: Decision::AccountNotFound(publisher) };

    #[k::requires(PublicationInput(digest, requested, fee) && !map::in_keys(digest, contracts) && map::in_keys(publisher, accounts))]
    select_account: {
        k: [Request::Publish(digest, component, Policy::Derived(interfaces), requested, fee)], contracts, publisher, accounts,
    } => {
        k: [Control::Funded(digest, component, interfaces, publisher, map::get(accounts, publisher), requested, fee)],
    };

    #[k::requires(requested <= previous)]
    refuse_nonce: {
        k: [Control::Funded(_, _, _, _, Account::Balance(previous, _), requested, _)], result: _,
    } => { k: [], result: Decision::NonceTooLow(previous, requested) };

    #[k::requires(requested > previous && fee > balance)]
    refuse_fee_after_nonce: {
        k: [Control::Funded(_, _, _, publisher, Account::Balance(previous, balance), requested, fee)], accounts, result: _,
    } => {
        k: [], accounts: map::update(accounts, publisher, Account::Balance(requested, balance)),
        result: Decision::InsufficientBalance(fee, balance),
    };

    #[k::requires(requested > previous && fee <= balance)]
    install_component: {
        k: [Control::Funded(digest, component, interfaces, publisher, Account::Balance(previous, balance), requested, fee)],
        contracts, accounts, blocks, result: _,
    } => {
        k: [], contracts: map::update(contracts, digest, Published::Contract(component, interfaces)),
        accounts: map::update(accounts, publisher, Account::Balance(requested, balance - fee)),
        blocks: list::concat(blocks, list::item(Action::Published(digest))),
        result: Decision::Stored(digest),
    };
}

#[k::end(finished)]
pub fn stored(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::Stored(_)), .. }: Publication,
) {
}

#[k::end(refused)]
pub fn rpc_unsupported_parameter(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::RpcRejected(Policy::UnsupportedParameter(_, _, _))), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "rpc-unsupported-parameter"
}

#[k::end(refused)]
pub fn rpc_unsupported_result(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::RpcRejected(Policy::UnsupportedResult(_, _))), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "rpc-unsupported-result"
}

#[k::end(refused)]
pub fn rpc_asynchronous(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::RpcRejected(Policy::Asynchronous(_, _))), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "rpc-asynchronous"
}

#[k::end(refused)]
pub fn duplicate(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::Duplicate(_)), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "already-exists"
}

#[k::end(refused)]
pub fn account_not_found(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::AccountNotFound(_)), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "account-not-found"
}

#[k::end(refused)]
pub fn nonce_too_low(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::NonceTooLow(_, _)), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "nonce-too-low"
}

#[k::end(refused)]
pub fn insufficient_balance(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::InsufficientBalance(_, _)), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "insufficient-balance"
}

#[k::end(refused)]
pub fn invalid_input(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::InvalidInput()), .. }: Publication,
) -> k::Term<k::builtin::string::String> {
    "invalid-input"
}
