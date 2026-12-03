abi Counter {
    fn increase(amount: u64);
    fn scale(factor: u64);
    fn reduce(divisor: u64);
    fn finish();
    event Finished(total: u64);
}

utxo CounterState {
    storage {
        let mut count: u64;
    }

    main fn new() {
        yield(Counter);
        emit Finished(count + 1);
    }

    impl Counter {
        fn increase(pub amount: u64) {
            count = count + amount;
        }
        fn scale(pub factor: u64) {
            count = count * factor;
        }
        fn reduce(pub divisor: u64) {
            count = count / divisor;
        }
        fn finish() {
            resume;
        }
    }
}

test "Stores the high bit" {
    let counter = CounterState::new();
    counter.increase(9223372036854775808);
}

test "Reads the high bit as unsigned" {
    let counter = CounterState::new();
    counter.increase(9223372036854775808);
    counter.reduce(2);
}

test "Addition overflows" {
    let counter = CounterState::new();
    counter.increase(18446744073709551615);
    counter.increase(1);
}

test "Multiplication overflows" {
    let counter = CounterState::new();
    counter.increase(9223372036854775808);
    counter.scale(2);
}

test "Division by zero traps" {
    let counter = CounterState::new();
    counter.reduce(0);
}

test "Resumed continuation overflows" {
    let counter = CounterState::new();
    counter.increase(18446744073709551615);
    counter.finish();
}
