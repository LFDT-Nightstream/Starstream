script fn run(value: u32, increment: bool) -> u32 {
    if (increment) {
        value + 1
    } else {
        (value + 1) - 1
    }
}
