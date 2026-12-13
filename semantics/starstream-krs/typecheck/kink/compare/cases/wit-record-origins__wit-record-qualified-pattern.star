import ledger from starstream:std/ledger;
fn inspect(input: ledger::PublicKey) -> u64 {
    let ledger::PublicKey { dummy } = input;
    dummy
}
