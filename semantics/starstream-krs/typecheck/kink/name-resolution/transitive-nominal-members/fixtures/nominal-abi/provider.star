abi Capability { fn value() -> i64; }
fn take(x: Utxo) -> Capability {
    if x is Capability { x } else { error }
}
