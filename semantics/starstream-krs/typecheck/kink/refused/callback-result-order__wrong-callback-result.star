token Coin {
    mint fn mint() { }

    impl Token {
        fn attach(to: Utxo) -> i64 { 7 }
        fn detach(source: Utxo) { }
    }
}
