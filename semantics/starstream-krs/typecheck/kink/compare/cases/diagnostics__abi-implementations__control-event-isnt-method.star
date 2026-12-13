abi MyAbi {
    fn balance();
    event Ping(amount: i64);
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn balance() {}
    }
}
