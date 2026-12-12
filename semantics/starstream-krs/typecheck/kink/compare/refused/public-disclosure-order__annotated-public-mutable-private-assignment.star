fn read(initial: i64, private_value: i64) -> i64 {
    let pub mut value: i64 = disclose(initial);
    value = private_value;
    value
}
