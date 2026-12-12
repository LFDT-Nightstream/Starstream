abi MyAbi {
    fn balance();
    fn total();
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn balance() {}
    }
}
