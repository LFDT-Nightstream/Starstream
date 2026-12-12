script fn take_byte(amount: u8) -> u8 {
    amount
}

script fn called() -> u8 {
    let computed = 2 * (3 + 256);
    take_byte(computed)
}
