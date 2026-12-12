script fn run(value: u8, increment: bool) -> u8 {
    if (increment) {
        return value + 1;
    } else {
        value
    }
}
