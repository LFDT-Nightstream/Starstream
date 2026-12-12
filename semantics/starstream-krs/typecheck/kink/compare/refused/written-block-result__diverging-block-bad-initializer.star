fn value() -> u8 {
    return 1;
    { return 7; let bad: u8 = true; }
}
