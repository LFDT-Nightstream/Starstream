struct Reading { data: ((i64, i64), i64) }
fn choose(reading: Reading) -> i64 {
    let Reading { data: ((value, true), (left, right)) } = reading else { return -1; };
    value
}
