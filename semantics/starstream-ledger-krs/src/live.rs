//! The ledger's current unspent outputs and tokens shared across submission and reads.

use crate::OutputRef;
use crate::snapshot::OutputSnapshot;
use k::builtin::{Bytes, Int};

k::sorts! {
    LiveOutput;
    TokenRef;
}

#[k::constructors(sort = LiveOutput, result = k::KResult)]
pub enum Live {
    #[k::symbol("liveOutput")]
    #[k::syntax("liveOutput({coroutine}, {output})")]
    Unspent { coroutine: OutputRef, output: OutputSnapshot },
}

/// Token minted as the `index`-th token of `transaction`.
#[k::constructors(sort = TokenRef, result = k::KResult)]
pub enum TokenId {
    #[k::symbol("tokenId")]
    #[k::syntax("tokenId({transaction}, {index})")]
    Id { transaction: Bytes, index: Int },
}
