abi Read {
    fn read() -> i64;
}

utxo Counter {
    main fn open() {
        yield(Read);
        return;
    }

    pub fn read_public() -> i64 { 3 }

    impl Read {
        fn read() -> i64 { 3 }
    }
}

fn combine(left: i64, right: i64) -> i64 {
    left + right
}

script fn probe() -> i64 {
    let handle = Counter::open();
    let erased: Utxo = handle;
    if erased is Read {
        combine(erased.read(), erased.read())
    } else {
        0
    }
}
