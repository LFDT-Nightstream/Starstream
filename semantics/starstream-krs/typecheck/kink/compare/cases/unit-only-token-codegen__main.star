token MyToken {
    storage {
        let mut marker: ();
    }

    mint fn mint() {
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}
