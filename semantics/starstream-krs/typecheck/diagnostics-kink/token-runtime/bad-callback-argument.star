token MyToken {
    mint fn mint() {}

    impl Token {
        fn attach(to: i64) {}
        fn detach(source: Utxo) {}
    }
}
