token CounterToken {
    storage {
        let mut count: u64;
    }

    mint fn issue() {
        count = 0;
    }

    impl Token {
        fn attach(to: Utxo) {
            count = count + 1;
        }
        fn detach(source: Utxo) {
            count = count - 2;
        }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

test "Detachment underflow traps" {
    let holder: Utxo = Holder::new();
    let t: CounterToken = CounterToken::issue();
    t.attach(holder);
    t.detach(holder);
}
