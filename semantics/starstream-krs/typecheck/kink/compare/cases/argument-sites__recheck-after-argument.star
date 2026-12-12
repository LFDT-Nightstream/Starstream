abi Read {
    fn read() -> i64;
}

fn take(value: i64) {}

fn take_two(left: i64, right: i64) {}

fn probe(handle: Utxo) {
    if handle is Read {
        take(handle.read());
    }
    if handle is Read {
        handle.read();
    }
}
