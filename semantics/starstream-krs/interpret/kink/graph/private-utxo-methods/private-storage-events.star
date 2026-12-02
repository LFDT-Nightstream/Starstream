abi Observation {
    event Read(value: i64);
}

utxo Foo {
    storage {
        let mut value: i64;
    }

    main fn new(pub initial: i64) {
        value = initial;
        yield();
    }

    fn hidden(x: i64) -> i64 {
        emit Read(value);
        value + x
    }

    pub fn get(x: i64) -> i64 {
        hidden(x)
    }
}

script fn invoke() {
    let first = Foo::new(35);
    let second = Foo::new(50);
    first.get(7);
    second.get(8);
}
