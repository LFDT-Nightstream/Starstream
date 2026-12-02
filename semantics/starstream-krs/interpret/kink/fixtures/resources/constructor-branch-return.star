abi Extra {
    fn extra();
}

abi Observations {
    event Value(value: i64);
}

utxo Counter {
    storage {
        let mut count: i64;
    }

    pub fn advance() {
        resume;
    }

    main fn new() {
        count = 10;
        yield();
        count = count + 100;
        yield(Extra);
        count = count + 1000;
        yield();
    }

    main fn other() {
        count = 40;
        if (false) {
            yield();
        } else {
            yield(Extra);
        }
    }

    main fn already_done() {
        count = 60;
        return;
    }

    pub fn add(x: i64) -> i64 {
        count = disclose(count + x);
        count
    }

    impl Extra {
        fn extra() { }
    }
}

test "Constructor chooses the false ABI branch" {
    let counter = Counter::other();
    emit Value(counter.add(2));
}

test "Constructor can return without yielding" {
    let counter = Counter::already_done();
}
