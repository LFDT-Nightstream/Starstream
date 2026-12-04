enum Reading { Data { data: (i64, u8) }, Missing }
fn choose(reading: Reading) -> i64 {
    let Reading::Data { data: (value, 0x100) } = reading else { return -1; };
    value
}
