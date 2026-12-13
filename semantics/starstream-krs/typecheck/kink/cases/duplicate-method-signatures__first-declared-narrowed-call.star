abi Read {
    fn read() -> i64;
    fn read() -> bool;
}

fn narrow(value: Utxo) -> i64 {
    if value is Read {
        value.read()
    } else {
        0
    }
}
