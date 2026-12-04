struct Reading { value: i64, ready: i64 }
fn choose(reading: Reading) -> i64 { let Reading { ready: true, value }: Reading = reading else { let ignored = 1; }; value }
