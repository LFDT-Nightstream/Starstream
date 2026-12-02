abi B {
    fn finish() -> i64;
}
abi C {
    fn finish() -> i64;
}
abi A {
    fn next(value: B, other: C) -> B;
}
utxo Holder {
    main fn new() {
        yield(A);
    }
    impl A {
        fn next(value: C, other: C) -> C {
            other
        }
    }
}
