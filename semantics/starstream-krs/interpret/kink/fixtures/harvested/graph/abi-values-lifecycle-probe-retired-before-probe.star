abi Read {
    fn read() -> i64;
}

utxo Counter {
    main fn open(active: bool) {
        if (!active) {
            return;
        }
        yield(Read);
        return;
    }

    pub fn read_public() -> i64 { 3 }

    impl Read {
        fn read() -> i64 { 3 }
    }
}

script fn probe() -> i64 {
    let handle = Counter::open(false);
    let erased: Utxo = handle;
    if erased is Read {
        erased.read()
    } else {
        0
    }
}
