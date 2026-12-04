struct Reading { value: i64, ready: bool, late: bool }
fn choose(reading: Reading) -> i64 {
    let Reading { late: false, value, ready: true } = reading else { return -25; };
    value
}
abi Observations { event Value(value: i64); }
test "Two ordinary record Boolean fields" {
    emit Value(choose(Reading { value: 51, ready: true, late: false }));
    emit Value(choose(Reading { value: 89, ready: false, late: false }));
    emit Value(choose(Reading { value: 90, ready: true, late: true }));
}
