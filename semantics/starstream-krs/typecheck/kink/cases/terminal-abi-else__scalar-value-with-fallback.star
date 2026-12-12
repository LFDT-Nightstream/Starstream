abi Read {
    fn ping();
    fn read() -> i64;
}

fn run(flag: bool, x: Utxo) -> i64 {
    let selected: i64 = if (flag) { 7 } else if x is Read { x.read() } else { 0 };
    selected
}
