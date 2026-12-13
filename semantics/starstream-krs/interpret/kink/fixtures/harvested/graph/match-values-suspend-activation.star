abi Trace { event Mark(value: i64); }
abi Continue { fn finish(); }
utxo Holder {
    main fn new() {
        let value: i64 = match true {
            true => { emit Mark(1); yield(Continue); emit Mark(2); 7 },
            false => { 8 },
        };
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
