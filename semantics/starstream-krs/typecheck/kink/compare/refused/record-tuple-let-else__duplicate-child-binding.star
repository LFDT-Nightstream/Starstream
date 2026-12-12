struct Reading { data: (i64, bool), value: i64 }
fn choose(reading: Reading) -> i64 {
    let Reading { data: (value, true), value } = reading else { return -1; };
    42
}
