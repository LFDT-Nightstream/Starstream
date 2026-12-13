utxo Counter {
    storage {
        let mut count: i64;
    }
    main fn new() {
        count = 7;
        yield();
        emit Value(11);
        count = count + 100;
        emit Value(12);
        return;
    }
    pub fn step() {
        resume;
    }
    pub fn peek() -> i64 {
        emit Value(20);
        count
    }
}

script fn probe(flag: bool) -> i64 {
    let first = Counter::new();
    let alias = first;
    let fresh = Counter::new();
    first.step();
    fresh.peek()
}

abi Observations {
    event Value(value: i64);
}

test "Resource lifetime" {
    emit Value(probe(false));
}
