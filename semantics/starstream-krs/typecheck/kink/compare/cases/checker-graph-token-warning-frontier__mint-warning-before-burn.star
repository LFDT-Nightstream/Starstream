token Counter {
    mint fn mint() {
        let _first = disclose(1);
    }

    burn fn burn() {}

    impl Token {
        fn attach(destination: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
