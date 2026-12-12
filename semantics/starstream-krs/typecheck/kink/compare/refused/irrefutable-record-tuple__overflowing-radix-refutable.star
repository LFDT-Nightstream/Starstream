struct Reading { data: (i64, u8) }
fn choose(reading: Reading) -> i64 {
    let Reading { data: (value, 0x100) } = reading;
    value
}
