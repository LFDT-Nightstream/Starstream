token MyToken {
    mint fn mint() -> u32 {
        0
    }

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
