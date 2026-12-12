abi Trace { event Mark(value: i64); }
fn mark(value: i64) -> i64 { emit Mark(value); value }
fn scrutinee(flag: bool) -> bool { emit Mark(2); flag }
fn sum(first: i64, middle: (), last: i64) -> i64 { first + last }
fn probe(flag: bool) -> i64 {
    sum(mark(1), match scrutinee(flag) {
        true => { return 7; },
        false => { emit Mark(8); () },
    }, mark(3))
}
test "abrupt" { emit Mark(probe(true)); }
test "normal" { emit Mark(probe(false)); }
