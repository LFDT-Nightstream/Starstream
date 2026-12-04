enum Reading { Data { data: (i64, bool) }, Missing }
fn choose(reading: i64) -> i64 {
    let Reading::Data { unknown: (value, true) } = reading else { return -1; };
    value
}
