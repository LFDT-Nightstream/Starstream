//! Apply decoded admin funding and read account and block state.

use crate::account::{Account, AccountQuantity, Credit, LedgerAccount};
use crate::block::{Action, LedgerAction};
use crate::reference::ValidDigest;
use k::builtin::{Bool, Bytes, Int, KSequence, List, Map, kequal, list, map};

k::sorts! { FundingRequest: k::KItem; FundingResult; }

#[k::constructors(sort = FundingRequest, result = k::KResult)]
pub enum Request {
    #[k::syntax("fundAccount({account}, {nonce}, {amount})")]
    Fund { account: Bytes, nonce: Int, amount: Int },
    #[k::syntax("readFundingAccount({account})")]
    GetAccount { account: Bytes },
    #[k::syntax("getFundingHeight")]
    GetHeight(),
    #[k::syntax("getFundingBlock({height})")]
    GetBlock { height: Int },
}

#[k::constructors(sort = FundingResult, result = k::KResult, internal)]
pub enum Decision {
    #[k::syntax("#fundingPending")]
    Pending(),
    #[k::syntax("#fundingCredited({account})")]
    Credited { account: Bytes },
    #[k::syntax("#fundingInvalidSignerCount({count})")]
    InvalidSignerCount { count: Int },
    #[k::syntax("#fundingInvalidInput")]
    InvalidInput(),
    #[k::syntax("#fundingNotAdmin({signer})")]
    NotAdmin { signer: Bytes },
    #[k::syntax("#fundingNonceTooLow({previous}, {requested})")]
    NonceTooLow { previous: Int, requested: Int },
    #[k::syntax("#fundingAccountFound({account})")]
    AccountFound { account: LedgerAccount },
    #[k::syntax("#fundingAccountAbsent({key})")]
    AccountAbsent { key: Bytes },
    #[k::syntax("#fundingHeight({height})")]
    Height { height: Int },
    #[k::syntax("#fundingBlockFound({action})")]
    BlockFound { action: LedgerAction },
    #[k::syntax("#fundingBlockAbsent({height})")]
    BlockAbsent { height: Int },
}

#[k::configuration]
pub struct Funding {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub admin: Bytes,
    #[k::cell]
    pub signers: List<Bytes>,
    #[k::cell(name = "adminNonce")]
    pub admin_nonce: Int,
    #[k::cell]
    pub accounts: Map<Bytes, LedgerAccount>,
    #[k::cell]
    pub blocks: List<LedgerAction>,
    #[k::cell]
    pub result: FundingResult,
}

impl Funding {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] request: FundingRequest,
        #[k::config_var(name = "ADMIN")] admin: Bytes,
        #[k::config_var(name = "SIGNERS", default = [])] signers: List<Bytes>,
        #[k::config_var(name = "ADMIN_NONCE", default = 0)] admin_nonce: Int,
        #[k::config_var(name = "ACCOUNTS", default = map::empty())] accounts: Map<Bytes, LedgerAccount>,
        #[k::config_var(name = "BLOCKS", default = [])] blocks: List<LedgerAction>,
    ) -> Self {
        Self { k: k::k![request], admin, signers, admin_nonce, accounts, blocks, result: Decision::Pending() }
    }
}

#[k::function(total, internal)]
pub fn ValidFunding(account: k::Term<Bytes>, nonce: k::Term<Int>, amount: k::Term<Int>) -> k::Term<Bool> {
    ValidDigest(account) && AccountQuantity(nonce) && AccountQuantity(amount)
}

k::rules! {
    for Funding;

    #[k::requires(list::size(signers) != 1)]
    refuse_signer_count: {
        k: [Request::Fund(_, _, _)], signers, result: _,
    } => { k: [], result: Decision::InvalidSignerCount(list::size(signers)) };

    #[k::requires(list::size(signers) == 1 && !ValidFunding(account, nonce, amount))]
    refuse_invalid_funding: {
        k: [Request::Fund(account, nonce, amount)], signers, result: _,
    } => { k: [], result: Decision::InvalidInput() };

    #[k::requires(list::size(signers) == 1 && ValidFunding(account, nonce, amount) && !kequal::eq(list::get(signers, 0), admin))]
    refuse_non_admin: {
        k: [Request::Fund(account, nonce, amount)], signers, admin, result: _,
    } => { k: [], result: Decision::NotAdmin(list::get(signers, 0)) };

    #[k::requires(list::size(signers) == 1 && ValidFunding(account, nonce, amount)
        && kequal::eq(list::get(signers, 0), admin) && nonce <= previous)]
    refuse_admin_nonce: {
        k: [Request::Fund(account, nonce, amount)], signers, admin, admin_nonce: previous, result: _,
    } => { k: [], result: Decision::NonceTooLow(previous, nonce) };

    #[k::requires(list::size(signers) == 1 && ValidFunding(account, nonce, amount)
        && kequal::eq(list::get(signers, 0), admin) && nonce > previous)]
    commit_funding: {
        k: [Request::Fund(account, nonce, amount)], signers, admin, admin_nonce: previous, accounts, blocks, result: _,
    } => {
        k: [], admin_nonce: nonce,
        accounts: map::update(accounts, account, Credit(map::get_or_default(accounts, account, Account::Balance(0, 0)), amount)),
        blocks: list::concat(blocks, list::item(Action::Funded(account, nonce, amount))),
        result: Decision::Credited(account),
    };

    #[k::requires(map::in_keys(account, accounts))]
    account_found: {
        k: [Request::GetAccount(account)], accounts, result: _,
    } => { k: [], result: Decision::AccountFound(map::get(accounts, account)) };

    #[k::requires(!map::in_keys(account, accounts))]
    account_absent: {
        k: [Request::GetAccount(account)], accounts, result: _,
    } => { k: [], result: Decision::AccountAbsent(account) };

    read_height: {
        k: [Request::GetHeight()], blocks, result: _,
    } => { k: [], result: Decision::Height(list::size(blocks)) };

    read_block: {
        k: [Request::GetBlock(height)], blocks, result: _,
    } => { k: [], result: LedgerBlock(height, blocks) };
}

#[k::function(partial)]
fn LedgerBlock(height: k::Term<Int>, blocks: k::Term<List<LedgerAction>>) -> k::Term<FundingResult> {
    if height >= 1 && height <= list::size(blocks) {
        Decision::BlockFound(list::get(blocks, height - 1))
    } else {
        Decision::BlockAbsent(height)
    }
}

#[k::end(finished)]
pub fn funded(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::Credited(_)), .. }: Funding,
) {
}

#[k::end(finished)]
pub fn found_account(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::AccountFound(_)), .. }: Funding,
) {
}

#[k::end(finished)]
pub fn got_height(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::Height(_)), .. }: Funding,
) {
}

#[k::end(finished)]
pub fn found_block(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::BlockFound(_)), .. }: Funding,
) {
}

#[k::end(refused)]
pub fn invalid_signer_count(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::InvalidSignerCount(_)), .. }: Funding,
) -> k::Term<k::builtin::string::String> {
    "invalid-signer-count"
}

#[k::end(refused)]
pub fn invalid_input(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::InvalidInput()), .. }: Funding,
) -> k::Term<k::builtin::string::String> {
    "invalid-input"
}

#[k::end(refused)]
pub fn not_admin(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::NotAdmin(_)), .. }: Funding,
) -> k::Term<k::builtin::string::String> {
    "not-admin"
}

#[k::end(refused)]
pub fn nonce_too_low(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::NonceTooLow(_, _)), .. }: Funding,
) -> k::Term<k::builtin::string::String> {
    "nonce-too-low"
}

#[k::end(refused)]
pub fn account_not_found(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::AccountAbsent(_)), .. }: Funding,
) -> k::Term<k::builtin::string::String> {
    "account-not-found"
}

#[k::end(refused)]
pub fn block_not_found(
    k::cells! { k: k::configuration::KCell(), result: k::configuration::Cell(Decision::BlockAbsent(_)), .. }: Funding,
) -> k::Term<k::builtin::string::String> {
    "block-not-found"
}
