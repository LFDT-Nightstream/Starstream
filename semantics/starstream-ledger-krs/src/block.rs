//! Ordered logical actions committed by ledger blocks.

use k::builtin::{Bytes, Int};

k::sorts! { LedgerAction; }

#[k::constructors(sort = LedgerAction, result = k::KResult)]
pub enum Action {
    #[k::syntax("fundAccountAction({account}, {nonce}, {amount})")]
    Funded { account: Bytes, nonce: Int, amount: Int },
    #[k::syntax("publishComponentAction({digest})")]
    Published { digest: Bytes },
    #[k::syntax("submitTransactionAction({digest})")]
    Submitted { digest: Bytes },
}
