import { PublicKey } from starstream:std/ledger;
fn inspect(input: PublicKey) -> u64 {
    let PublicKey { dummy } = input;
    dummy
}
