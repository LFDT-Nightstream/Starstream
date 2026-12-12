abi Read {
    fn read() -> i64;
}

fn take(value: i64) {}

fn take_two(left: i64, right: i64) {}

fn probe(left: Utxo, right: Utxo) {
    if left is Read {
        if right is Read {
            take_two(left.read(), right.read());
        }
    }
}
