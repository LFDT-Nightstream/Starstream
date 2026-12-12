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
        fn next(value: B, other: C) -> B {
            value
        }
    }
}
fn call(action: A, wrong: C) -> B {
    action.next(wrong, wrong)
}
