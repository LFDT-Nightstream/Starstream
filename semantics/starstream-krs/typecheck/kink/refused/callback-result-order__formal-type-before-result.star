token Coin {
    mint fn mint() { }

    impl Token {
        fn attach(to: i64) -> i64 { 7 }
        fn detach(source: Utxo) { }
    }
}
