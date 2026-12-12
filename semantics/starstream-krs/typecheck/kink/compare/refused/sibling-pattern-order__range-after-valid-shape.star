enum Reading { Data { first: (i64, u8), second: i64 }, Missing }
fn choose(reading: Reading) -> i64 {
    let Reading::Data { first: (value, 0x100), second: _ } = reading else { return -1; };
    value
}
