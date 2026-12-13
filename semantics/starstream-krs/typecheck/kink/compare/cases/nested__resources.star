utxo Counter {
    main fn create() {}
}

token Coin {
    mint fn issue() {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
