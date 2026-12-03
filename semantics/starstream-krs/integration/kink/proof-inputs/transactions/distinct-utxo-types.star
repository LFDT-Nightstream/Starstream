
    abi Finishable {
        fn bump();
        fn finish();
    }
    abi Resettable {
        fn advance();
        fn reset();
    }
    utxo FinishableCounter {
        storage { let mut count: u64; }
        main fn new(pub initial: u64) {
            count = initial;
            yield(Finishable);
        }
        impl Finishable {
            fn bump() { count = count + 1; }
            fn finish() { resume; }
        }
    }
    utxo ResettableCounter {
        storage { let mut value: u64; }
        main fn new(pub initial: u64) {
            value = initial;
            yield(Resettable);
        }
        impl Resettable {
            fn advance() { value = value + 1; }
            fn reset() { value = 0; }
        }
    }
    script fn example() {
        let a = FinishableCounter::new(10);
        let b = ResettableCounter::new(20);
        a.bump();
        b.advance();
        a.bump();
        b.reset();
        b.advance();
    }
