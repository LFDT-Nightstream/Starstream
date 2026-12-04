enum Reading { Data { data: (i64, bool) }, Missing }
fn choose(reading: Reading) -> i64 {
    let Reading::Data { data: (value, true) } = reading else { return -1; };
    value
}
