utxo Counter {
    main fn open() {
        yield();
    }

    pub fn value(argument: i64) -> i64 { argument }
}

fn check(flag: bool) -> i64 {
    (if (flag) { Counter::open() } else { 5 }).value(missing_argument)
}
