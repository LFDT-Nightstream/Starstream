abi MyAbi {
    fn balance(amount: i64);
    fn second(flag: bool);
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn second(flag: i64) {}
        fn balance() {}
    }
}
