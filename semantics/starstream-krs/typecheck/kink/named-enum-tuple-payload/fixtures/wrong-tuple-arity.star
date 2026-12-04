enum Reading { Data { data: (i64, bool, bool) }, Missing }
fn choose(reading: Reading) -> i64 {
    let Reading::Data { data: (value, true) } = reading else { return -1; };
    42
}
