token CounterToken {
    storage {
        let mut count: u64;
    }

    mint fn issue() {
        count = 18446744073709551615;
    }

    impl Token {
        fn attach(to: Utxo) {
            count = count + 1;
        }
        fn detach(source: Utxo) { }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

test "Attachment overflow traps" {
    let holder: Utxo = Holder::new();
    let t: CounterToken = CounterToken::issue();
    t.attach(holder);
}
