utxo Counter {
    storage {
        let mut count: i64;
    }
    main fn new() {
        yield();
        return;
    }
    pub fn step() {
        resume;
    }
    pub fn peek() -> i64 {
        count
    }
}

script fn probe(flag: bool) -> i64 {
    let first = Counter::new();
    first.step();
    first.peek()
}

abi Observations {
    event Value(value: i64);
}

test "Resource lifetime" {
    emit Value(probe(false));
}
