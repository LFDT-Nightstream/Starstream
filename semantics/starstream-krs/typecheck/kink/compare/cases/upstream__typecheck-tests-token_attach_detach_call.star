token MyToken {
    mint fn mint() {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}

script fn move_token(source: Utxo, dest: Utxo) {
    let t = MyToken::mint();
    t.attach(source);
    t.detach(source);
    t.attach(dest);
}
