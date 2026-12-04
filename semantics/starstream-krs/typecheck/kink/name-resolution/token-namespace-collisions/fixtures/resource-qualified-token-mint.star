token Counter {
    mint fn open() {}
    impl Token { fn attach(to: Utxo) {} fn detach(source: Utxo) {} }
}
