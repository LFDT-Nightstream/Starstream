token PriorToken {
    storage {}

    mint fn mint() {}

    impl Token {
        fn attach(destination: Utxo) {}
        fn detach(source: Utxo) {}
    }
}

token Counter {
    storage {}

    mint fn mint() {}

    impl Token {
        fn attach() {
            missing;
        }
        fn detach(source: Utxo) {}
    }
}
