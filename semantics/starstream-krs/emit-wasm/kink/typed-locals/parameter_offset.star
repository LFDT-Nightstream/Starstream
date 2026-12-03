script fn shifted(value: i64) -> i64 {
    let narrow: u8 = 0xFF;
    let copied: u8 = narrow;
    let widened = value + 3;
    widened
}
