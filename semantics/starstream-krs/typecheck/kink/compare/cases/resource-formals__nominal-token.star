token Coin {
    mint fn mint() {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}

fn probe(value: (Coin, i64)) {}
