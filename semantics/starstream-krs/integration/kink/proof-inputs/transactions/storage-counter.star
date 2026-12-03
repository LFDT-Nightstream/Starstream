
    abi Counter {
        fn add(value: u64);
    }

    utxo CounterUtxo {
        storage { let mut count: u64; }

        main fn new(pub initial: u64) {
            count = initial;
            yield(Counter);
        }

        impl Counter {
            fn add(pub value: u64) {
                count = count + value;
            }
        }
    }

    script fn example() {
        let counter = CounterUtxo::new(55);
        counter.add(13);
    }
