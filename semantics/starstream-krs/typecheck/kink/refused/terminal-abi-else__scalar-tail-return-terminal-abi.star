abi Read {
    fn ping();
    fn read() -> i64;
}

fn run(flag: bool, x: Utxo) -> i64 {
    if (flag) { return 7; } else if x is Read { return x.read(); }
}
