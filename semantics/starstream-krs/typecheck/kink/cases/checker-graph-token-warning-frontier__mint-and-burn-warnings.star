token Counter {
    mint fn mint() {
        let _first = disclose(1);
    }

    burn fn burn() {
        let _second = disclose(2);
    }

    impl Token {
        fn attach(destination: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
