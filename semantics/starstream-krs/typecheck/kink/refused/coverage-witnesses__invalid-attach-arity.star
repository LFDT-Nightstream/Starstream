token Counter {
    storage {}

    mint fn mint() {}

    impl Token {
        fn attach() {}
        fn detach(source: Utxo) {}
    }
}
