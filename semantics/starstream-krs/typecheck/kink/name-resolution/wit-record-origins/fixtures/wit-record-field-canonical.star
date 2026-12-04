import { PublicKey } from starstream:std/ledger;
struct Holder { key: PublicKey }
fn inspect(input: Holder) -> u64 {
    let Holder { key: PublicKey { dummy } } = input;
    dummy
}
