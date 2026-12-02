abi MyAbi {
    fn hello() -> i32;
}

utxo Provider {
    main fn new() {
        yield(MyAbi);
    }

    impl MyAbi {
        fn hello() -> i32 {
            42
        }
    }
}
