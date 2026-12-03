//! Decoded ledger account state, with the nonce used by publication and submission.

use k::builtin::{Bool, Int};

k::sorts! { LedgerAccount; }

#[k::constructors(sort = LedgerAccount, result = k::KResult)]
pub enum Account {
    #[k::syntax("ledgerAccount({nonce}, {balance})")]
    Balance { nonce: Int, balance: Int },
}

#[k::function(total, internal)]
pub fn AccountQuantity(value: k::Term<Int>) -> k::Term<Bool> {
    value >= 0 && value <= 18_446_744_073_709_551_615
}

#[k::function(total, internal)]
pub fn Credit(account: k::Term<LedgerAccount>, amount: k::Term<Int>) -> k::Term<LedgerAccount>;

k::equations! {
    for Credit;
    credit_account: (Account::Balance(nonce, balance), amount) =>
        Account::Balance(nonce, BoundedBalance(balance + amount));
}

#[k::function(total)]
fn BoundedBalance(balance: k::Term<Int>) -> k::Term<Int> {
    if balance > 18_446_744_073_709_551_615 { 18_446_744_073_709_551_615 }
    else { balance }
}
