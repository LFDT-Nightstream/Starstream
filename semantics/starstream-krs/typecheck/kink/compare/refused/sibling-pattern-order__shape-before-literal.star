enum Reading { Data { first: (i64, i64), second: i64 }, Missing }
fn choose(reading: Reading) -> i64 {
    let Reading::Data { second: (left, right), first: (value, true) } = reading else { return -1; };
    value
}
