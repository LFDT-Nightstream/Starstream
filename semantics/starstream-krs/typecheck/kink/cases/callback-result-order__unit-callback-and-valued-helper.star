token Coin {
    mint fn mint() { }

    fn count() -> i64 { 7 }

    impl Token {
        fn attach(to: Utxo) { count(); }
        fn detach(source: Utxo) { }
    }
}
