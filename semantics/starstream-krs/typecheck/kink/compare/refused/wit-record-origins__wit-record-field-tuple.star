import { PublicKey as WireKey } from starstream:std/ledger;
struct Holder { pair: (WireKey, bool) }
fn inspect(input: Holder) -> u64 {
    let Holder { pair: (WireKey { dummy }, _) } = input;
    dummy
}
