
    abi Counter {
        fn increment();
        fn finish();
    }

    utxo CounterUtxo {
        storage { let mut count: u64; }

        main fn new(pub initial: u64) {
            count = initial;
            yield(Counter);
        }

        impl Counter {
            fn increment() {
                count = count + 1;
            }
            fn finish() {
                resume;
            }
        }
    }

    script fn example() {
        let a = CounterUtxo::new(10);
        let b = CounterUtxo::new(20);
        let c = CounterUtxo::new(30);
        c.increment();
        a.increment();
        b.finish();
    }
