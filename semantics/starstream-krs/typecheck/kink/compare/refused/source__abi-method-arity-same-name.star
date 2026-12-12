abi Other {
    fn hello(first: i64, second: i64);
}

abi Target {
    fn first();
    fn hello();
}

utxo Example {
    impl Target {
        fn first() { }
        fn hello(value: i64) { }
    }
}
