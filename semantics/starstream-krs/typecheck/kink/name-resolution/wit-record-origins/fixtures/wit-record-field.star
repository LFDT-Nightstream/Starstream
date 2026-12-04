import { PublicKey as WireKey } from starstream:std/ledger;
struct Holder { key: WireKey }
fn inspect(input: Holder) -> u64 {
    let Holder { key: WireKey { dummy } } = input;
    dummy
}
