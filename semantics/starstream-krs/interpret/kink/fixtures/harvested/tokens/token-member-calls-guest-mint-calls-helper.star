token Coin {
    storage {
        let mut count: u64;
    }

    fn increment() {
        count = count + 3;
    }

    mint fn issue(initial: u64) {
        count = disclose(initial);
        increment();
    }

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
