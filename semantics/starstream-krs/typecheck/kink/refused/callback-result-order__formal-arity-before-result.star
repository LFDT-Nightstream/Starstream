token Coin {
    mint fn mint() { }

    impl Token {
        fn attach() -> i64 { 7 }
        fn detach(source: Utxo) { }
    }
}
