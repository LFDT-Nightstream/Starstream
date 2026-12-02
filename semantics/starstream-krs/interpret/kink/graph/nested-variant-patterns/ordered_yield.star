abi Continue { fn finish(); }
abi Observation { event Value(value: i64); }

enum Inner { Hit(i64), Miss }
enum Outer { Boxed(i64, Inner), Empty }

utxo Holder {
    main fn new(boxed: bool) {
        let candidate: Outer = if (boxed) { Outer::Boxed(77, Inner::Miss) } else { Outer::Empty };
        let picked: i64 = match candidate {
            Outer::Boxed(leaked, Inner::Hit(n)) => { leaked + n },
            _ => { emit Value(1); yield(Continue); emit Value(2); 11 },
        };
        emit Value(picked);
    }

    impl Continue {
        fn finish() { resume; }
    }
}

test "same arm from two tags" {
    let first = Holder::new(true);
    let second = Holder::new(false);
    first.finish();
    second.finish();
}
