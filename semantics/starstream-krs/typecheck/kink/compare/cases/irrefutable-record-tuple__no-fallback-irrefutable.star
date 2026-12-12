struct Reading { data: (i64, bool) }
fn choose(reading: Reading) -> i64 {
    let Reading { data: (value, _) } = reading;
    value
}
