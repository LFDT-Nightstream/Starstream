abi Continue { fn finish(); }
abi Observation { event Value(value: i64); }

enum Inner { Hit, Miss }
enum Outer { Boxed(Inner), Empty }

utxo Holder {
    main fn new() {
        let picked: i64 = match Outer::Boxed(Inner::Miss) {
            Outer::Boxed(Inner::Hit) => { 0 },
            _ => { yield(Continue); 11 },
        };
        emit Value(picked);
        yield(Continue);
        emit Value(22);
    }

    impl Continue {
        fn finish() { resume; }
    }
}

test "A later source yield has a different point" {
    let holder = Holder::new();
    holder.finish();
    holder.finish();
}
