abi MyAbi {
    fn move_funds(amount: i64, flag: bool);
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn move_funds(n: bool, enabled: bool) {}
    }
}
