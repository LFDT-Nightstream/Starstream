abi MyAbi {
    fn balance() -> i64;
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn balance() -> bool { true }
    }
}
