struct Reading { data: (i64, u8) }
fn choose(reading: Reading) -> i64 {
    let Reading { data: (value, 0x2a) } = reading;
    value
}
