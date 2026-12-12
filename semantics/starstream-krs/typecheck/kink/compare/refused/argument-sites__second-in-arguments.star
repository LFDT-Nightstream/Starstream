abi Read {
    fn read() -> i64;
}

fn take(value: i64) {}

fn take_two(left: i64, right: i64) {}

fn probe(handle: Utxo) {
    if handle is Read {
        take_two(handle.read(), handle.read());
    }
}
