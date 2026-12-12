enum Choice {
    Hit { ready: bool },
    Missing,
}

abi Advance { fn next(); }
abi Observations { event Value(value: i64); }

utxo Holder {
    main fn new() {
        let choice = Choice::Hit { ready: false };
        let Choice::Hit { ready: true } = choice else {
            yield(Advance);
            emit Value(-31);
            return;
        };
        yield(Advance);
        emit Value(42);
    }

    impl Advance {
        fn next() { resume; }
    }
}

test "Enum record fallback has one yield site" {
    let holder = Holder::new();
    holder.next();
}
