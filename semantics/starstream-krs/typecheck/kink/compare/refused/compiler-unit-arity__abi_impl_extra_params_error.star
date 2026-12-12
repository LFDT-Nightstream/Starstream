abi MyAbi {
    fn transfer(amount: i64);
}

utxo Foo {
    main fn new() {
        yield(MyAbi);
    }

    impl MyAbi {
        fn transfer(amount: i64, extra: i64) {}
    }
}
