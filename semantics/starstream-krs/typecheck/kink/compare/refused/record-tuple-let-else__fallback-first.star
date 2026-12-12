struct Reading { data: i64 }
fn choose(reading: Reading) -> i64 {
    let Reading { data: (value, true) } = reading else { 0; };
    42
}
