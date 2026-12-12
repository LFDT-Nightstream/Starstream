token Counter {
    storage {}

    mint fn mint() {}

    impl Token {
        fn attach(destination: i64) {}
        fn detach() {}
    }
}
