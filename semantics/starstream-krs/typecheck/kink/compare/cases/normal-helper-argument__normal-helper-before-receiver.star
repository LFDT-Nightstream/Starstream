utxo Counter {
    main fn open() {
        yield();
        return;
    }

    pub fn read() -> i64 { 3 }
}

fn read_from(value: Counter) -> i64 {
    value.read()
}

script fn probe() -> i64 {
    let value = Counter::open();
    read_from(value);
    value.read()
}
