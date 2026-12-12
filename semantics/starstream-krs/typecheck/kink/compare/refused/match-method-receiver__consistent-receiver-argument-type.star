utxo Meter {
    main fn open() {
        yield();
    }

    pub fn read() -> i64 { 5 }

    pub fn measure(value: i64, flag: bool) -> i64 {
        if (flag) { value } else { 0 }
    }
}

fn choose(flag: bool) -> i64 {
    (match flag {
        true => { Meter::open() },
        false => { Meter::open() },
    }).measure(false, missing)
}
