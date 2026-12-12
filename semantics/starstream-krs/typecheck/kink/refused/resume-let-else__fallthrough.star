abi Observations { event Value(value: i64); }

utxo Holder {
    main fn new() {
        yield();
        emit Value(7);
        yield();
    }

    pub fn advance(input: Option<(i64, bool)>) {
        let Option::Some((value, true)) = input else { emit Value(0); };
        emit Value(value);
    }
}

test "Observe" {
    let holder = Holder::new();
    holder.advance(Option::Some((42, true)));
    holder.advance(Option::Some((99, false)));
}
