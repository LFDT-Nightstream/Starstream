abi B {
    fn finish() -> i64;
}
abi A {
    fn next() -> B;
}
utxo Holder {
    main fn new() {
        yield(A);
    }
    impl A {
        fn next() -> B {
            error
        }
    }
}
