struct Reading { value: i64, ready: bool }
fn choose(reading: Reading) -> i64 { let Reading { ready: true, value } = reading; value }
