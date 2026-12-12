abi B {
    fn finish() -> i64;
}
abi A {
    fn next(value: B) -> B;
}
utxo Holder {
    main fn new() {
        yield(A);
    }
    impl A {
        fn next(value: B) -> Unknown {
            value
        }
    }
}
