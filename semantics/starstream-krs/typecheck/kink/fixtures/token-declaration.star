token MyToken {
    storage {
        indexed let mut supply: u32;
        let mut owner: u64;
    }

    mint fn mint() {
        supply = 1;
    }

    burn fn burn() {
        supply = 0;
    }

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }

    fn helper() {}
}
