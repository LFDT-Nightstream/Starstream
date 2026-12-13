abi Read {
    fn ping();
    fn read() -> i64;
}

fn run(flag: bool, x: Utxo) {
    let selected: () = if (flag) { () } else if x is Read { x.ping() };
    x.ping();
    selected
}
