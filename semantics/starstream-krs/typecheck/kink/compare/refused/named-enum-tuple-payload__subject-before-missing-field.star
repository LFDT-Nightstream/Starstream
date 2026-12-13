enum Reading { Data { data: (i64, bool), spare: i64 }, Missing }
fn choose(reading: i64) -> i64 {
    let Reading::Data { data: (value, true) } = reading else { return -1; };
    value
}
