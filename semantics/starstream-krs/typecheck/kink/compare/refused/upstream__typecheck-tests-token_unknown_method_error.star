token MyToken {
    mint fn mint() {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}

script fn go(to: Utxo) {
    let t = MyToken::mint();
    t.transfer(to);
}
