utxo Meter {
    main fn open() {
        yield();
    }

    pub fn read() -> i64 { 5 }

    pub fn measure(value: i64, flag: bool) -> i64 {
        if (flag) { value } else { 0 }
    }
}

fn choose() -> i64 {
    let meter = { Meter::open() };
    (meter.measure)(missing, true)
}
