enum Reading { Data { first: (i64, i64), second: i64 }, Missing }
fn choose(reading: Reading) -> i64 {
    let Reading::Data { first: (value, true), second: (left, right) } = reading else { return -1; };
    value
}
