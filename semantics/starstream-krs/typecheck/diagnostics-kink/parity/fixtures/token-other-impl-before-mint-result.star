abi Other {
    fn check();
}

token NoTokenImpl {
    mint fn mint() -> u32 {
        0
    }

    impl Other {}
}
