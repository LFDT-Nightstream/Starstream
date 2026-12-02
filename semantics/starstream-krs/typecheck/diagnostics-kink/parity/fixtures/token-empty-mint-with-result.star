token Annotated {
    mint fn mint(amount: u32) -> u32 {}

    impl Token {
        fn attach(to: Utxo) {}
        fn detach(source: Utxo) {}
    }
}
