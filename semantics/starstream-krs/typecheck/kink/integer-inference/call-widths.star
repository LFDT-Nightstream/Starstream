script fn take_byte(amount: u8) -> u8 {
    amount
}

script fn narrowed_by_call() -> i64 {
    let computed = (2 + 3) * 4;
    take_byte(computed);
    0
}

script fn nested_call() -> u8 {
    take_byte(take_byte(2 * (3 + 4)) + 1)
}
