abi Trace { event Mark(value: i64); }
test "while-test" {
    let mut n: i64 = 0;
    while (match n < 2 {
        true => { emit Mark(2); true },
        false => { false },
    }) {
        n = n + 1;
    }
    emit Mark(n);
}
