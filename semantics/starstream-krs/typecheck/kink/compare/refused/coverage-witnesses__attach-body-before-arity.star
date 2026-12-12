token Counter {
    storage {}

    mint fn mint() {}

    impl Token {
        fn attach() {
            missing;
        }
        fn detach(source: Utxo) {}
    }
}
