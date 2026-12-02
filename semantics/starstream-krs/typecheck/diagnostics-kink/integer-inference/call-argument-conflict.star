script fn take_byte(amount: u8) -> u8 {
    amount
}

script fn called(value: u16) -> u8 {
    take_byte(value + 1)
}
