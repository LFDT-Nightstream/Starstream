script fn signed_minima() -> i64 {
    let byte: i8 = -0x80;
    let short: i16 = -32768;
    let word: i32 = -2147483648;
    byte;
    short;
    word;
    -9223372036854775808
}

script fn unsigned_maxima() -> u64 {
    let byte: u8 = 0xFF;
    let short: u16 = 0b1111111111111111;
    let word: u32 = 0o37777777777;
    byte;
    short;
    word;
    18446744073709551615
}
