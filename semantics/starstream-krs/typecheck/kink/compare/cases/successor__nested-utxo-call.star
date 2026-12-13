fn receive(value: (Utxo, i64)) -> i64 {
    1
}

fn probe(handle: Utxo) -> i64 {
    receive((handle, 42))
}
