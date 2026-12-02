token HighWord {
    storage {
        indexed let mut count: u32;
    }

    mint fn issue() {
        count = 4294967295;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}
