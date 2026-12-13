abi Extra { fn value(); }
utxo Foo {
    main fn new() { yield(); }
    pub fn value() {}
    impl Extra { fn value() {} }
}
