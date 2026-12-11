abi Observations {
    event Updated(value: u64);
}

token CounterToken {
    storage {
        let mut count: u64;
    }

    mint fn issue() {
        count = 9223372036854775809;
    }

    impl Token {
        fn attach(to: Utxo) {
            count = count - 1;
            count = count + 1;
            emit Updated(count);
        }
        fn detach(source: Utxo) { }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

test "Addition above the signed boundary" {
    let holder: Utxo = Holder::new();
    let t: CounterToken = CounterToken::issue();
    t.attach(holder);
}
