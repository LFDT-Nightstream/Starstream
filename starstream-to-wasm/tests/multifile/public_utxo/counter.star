utxo Counter {
    main fn new() {
        yield();
    }

    pub fn value() -> i64 {
        42
    }
}

token Coin {
    storage {
        let mut amount: i64;
    }

    mint fn mint(pub value: i64) {
        amount = value;
    }

    pub fn value() -> i64 {
        amount
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}
