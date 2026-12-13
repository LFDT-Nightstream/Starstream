token Counter {
    storage {}

    mint fn mint() {}

    impl Token {
        fn attach() {
            let _value = disclose(1);
        }
        fn detach(source: Utxo) {
            missing;
        }
    }
}
