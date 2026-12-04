struct Reading { data: (i64, (i64, i64)) }
fn choose(reading: Reading) -> i64 {
    let Reading { data: ((left, right), (value, true)) } = reading else { return -1; };
    value
}
