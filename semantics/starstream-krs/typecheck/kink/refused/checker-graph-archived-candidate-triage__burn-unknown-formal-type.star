token Sample {
    mint fn create() {}

    burn fn destroy(amount: MissingType) {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
