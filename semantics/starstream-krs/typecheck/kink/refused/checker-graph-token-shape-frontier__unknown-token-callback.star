token MyToken {
    mint fn mint() {}
    impl Token {
        fn attach(to: Utxo) {}
        fn inspect(origin: Utxo) {}
    }
}
