script fn check(value: u8) -> i64 {
    match value {
        16 => { 10 },
        0x10 => { 20 },
        _ => { 30 },
    }
}
