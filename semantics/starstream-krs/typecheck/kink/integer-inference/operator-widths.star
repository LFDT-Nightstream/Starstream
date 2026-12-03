script fn parameter(value: u8) -> u8 {
    let incremented = value + 1;
    incremented * 2
}

script fn assignment(value: u16) -> i64 {
    let mut adjusted = 1 + 2 * 3;
    adjusted = value + 4;
    0
}

script fn returned() -> i8 {
    let computed = 2 * (3 + 4);
    computed
}

script fn negated(value: i16) -> i16 {
    let computed = -(value + 2);
    computed
}

script fn independent(value: u8) -> u16 {
    let narrow = value + 1;
    narrow * 2;
    let wide = 300;
    wide + 1
}

script fn defaulted() -> bool {
    let computed = 2 * (3 + 4);
    computed;
    true
}
