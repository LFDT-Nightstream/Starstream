struct Reading { data: (i64, bool, bool) }
fn choose(reading: Reading) -> i64 {
    let Reading { data: (value, true) } = reading;
    42
}
