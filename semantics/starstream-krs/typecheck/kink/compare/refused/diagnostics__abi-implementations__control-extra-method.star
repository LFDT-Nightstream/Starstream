abi MyAbi {
    fn balance();
}

utxo Foo {
    main fn new() { yield(MyAbi); }

    impl MyAbi {
        fn balance() {}
        fn total() {}
    }
}
