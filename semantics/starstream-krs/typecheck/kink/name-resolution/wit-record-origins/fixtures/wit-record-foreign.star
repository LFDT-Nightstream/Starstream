import { PublicKey as WireKey } from starstream:std/ledger;
struct LocalKey { dummy: u64 }
fn inspect(input: WireKey) -> u64 {
    let LocalKey { dummy } = input;
    dummy
}
