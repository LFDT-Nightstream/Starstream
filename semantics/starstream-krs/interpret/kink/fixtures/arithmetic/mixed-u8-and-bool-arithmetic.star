script fn run(value: u8, increment: bool) -> u8 {
    if (increment) {
        value + 1
    } else {
        (value + 1) - 1
    }
}
