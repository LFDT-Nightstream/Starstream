token MyToken {
    mint fn mint() {
        resume;
    }

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
