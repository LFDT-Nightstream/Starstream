token MyToken {
    mint fn merge(a: MyToken) {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
