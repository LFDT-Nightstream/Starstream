import { PublicKey as WireKey } from starstream:std/ledger;
fn inspect(input: WireKey) -> u64 {
    let WireKey { dummy } = input else { return 0; };
    dummy
}
