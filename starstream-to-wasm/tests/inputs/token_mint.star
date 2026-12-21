token MyToken {
    storage {
        indexed let mut supply: u32;
    }

    mint fn mint() {
        supply = 1;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

token Stateless {
    mint fn mint() { }

    burn fn burn() { }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

test "Token without storage" {
    let t = Stateless::mint();
    t.burn();
}
