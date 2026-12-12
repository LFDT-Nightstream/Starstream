abi Read {
    fn read() -> i64;
    fn read() -> bool;
}

fn narrow(value: Utxo) -> bool {
    if value is Read {
        value.read()
    } else {
        false
    }
}
