abi MyAbi {
    fn move_funds(amount: i64);
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn move_funds() { undefined; }
    }
}
