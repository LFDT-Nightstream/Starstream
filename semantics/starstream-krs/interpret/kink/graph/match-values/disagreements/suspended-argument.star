abi Trace { event Mark(value: i64); }
abi Continue { fn finish(); }
fn mark(value: i64) -> i64 { emit Mark(value); value }
fn finish(first: i64, middle: (), last: i64) -> i64 { first + last }
utxo Holder {
    main fn new() {
        let value: i64 = finish(mark(4), match true {
            true => { emit Mark(1); yield(Continue); emit Mark(2); () },
            false => { () },
        }, mark(7));
        emit Mark(value);
    }
    impl Continue {
        fn finish() { resume; }
    }
}
test "complete value after resume" {
    let holder = Holder::new();
    holder.finish();
}
