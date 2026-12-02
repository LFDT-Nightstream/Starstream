abi Checked {
    fn add_left(divisor: u64);
    fn add_right(divisor: u64);
    fn mul_left(divisor: u64);
    fn mul_right(divisor: u64);
    fn div_left(divisor: u64);
    fn finish();
    event Finished(total: u64);
}

utxo CheckedState {
    storage {
        let mut count: u64;
    }

    main fn new() {
        yield(Checked);
        emit Finished(count);
    }

    impl Checked {
        fn add_left(pub divisor: u64) {
            count = (1 / divisor) + 1;
        }
        fn add_right(pub divisor: u64) {
            count = 1 + (1 / divisor);
        }
        fn mul_left(pub divisor: u64) {
            count = (1 / divisor) * 0;
        }
        fn mul_right(pub divisor: u64) {
            count = 0 * (1 / divisor);
        }
        fn div_left(pub divisor: u64) {
            count = (1 / divisor) / 1;
        }
        fn finish() {
            resume;
        }
    }
}

test "Addition left operand traps" {
    let checked = CheckedState::new();
    checked.add_left(0);
}
test "Addition right operand traps" {
    let checked = CheckedState::new();
    checked.add_right(0);
}
test "Multiplication left operand traps" {
    let checked = CheckedState::new();
    checked.mul_left(0);
}
test "Multiplication right operand traps" {
    let checked = CheckedState::new();
    checked.mul_right(0);
}
test "Division numerator traps" {
    let checked = CheckedState::new();
    checked.div_left(0);
}
