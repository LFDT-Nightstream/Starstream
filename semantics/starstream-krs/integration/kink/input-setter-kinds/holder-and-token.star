token MyToken {
    storage { let mut count: u32; }
    mint fn new() { count = 0; }
    impl Token {
        fn attach(to: Utxo) { count = count + 1; }
        fn detach(source: Utxo) { count = count - 1; }
    }
}
utxo Holder {
    main fn new() { yield(); }
}
