contract;

abi Consumable {
    fn consume(input: u64);
}

utxo Counter {
    storage {
        let mut saved: u64;
    }

    main fn new(pub initial: u64) {
        saved = initial;
        yield(Consumable);
    }

    impl Consumable {
        fn consume(input: u64) {
            if (input != saved) {
                error;
            }
            resume;
        }
    }
}

script fn create_counter(initial: u64) -> Counter {
    Counter::new(initial)
}

script fn consume_counter(counter: Counter, input: u64) {
    counter.consume(input)
}

test "Consume returned UTXO" {
    let counter = create_counter(42);
    consume_counter(counter, 42);
}

test "Retain returned UTXO" {
    create_counter(42);
}

test "Reject wrong stored value" {
    let counter = create_counter(42);
    consume_counter(counter, 41);
}
