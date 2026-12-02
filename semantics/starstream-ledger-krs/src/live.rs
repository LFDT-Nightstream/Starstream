//! The ledger's current unspent outputs shared across submission and reads.

use crate::OutputRef;
use crate::snapshot::OutputSnapshot;

k::sorts! { LiveOutput; }

#[k::constructors(sort = LiveOutput, result = k::KResult)]
pub enum Live {
    #[k::symbol("liveOutput")]
    #[k::syntax("liveOutput({coroutine}, {output})")]
    Unspent { coroutine: OutputRef, output: OutputSnapshot },
}
