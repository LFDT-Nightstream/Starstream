utxo Meter {
    main fn open() {
        yield();
    }

    pub fn measure(value: i64, flag: bool) -> i64 {
        if (flag) { value } else { 0 }
    }
}

fn choose() -> i64 {
    let meter = { Meter::open() };
    (meter.measure)(7, true,)
}
