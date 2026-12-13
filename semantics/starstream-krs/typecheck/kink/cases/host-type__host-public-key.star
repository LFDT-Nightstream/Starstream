import context from starstream:std;

fn identity(key: context::ledger::PublicKey) -> context::ledger::PublicKey {
    key
}
