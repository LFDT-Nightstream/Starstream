
script fn overflow_test() -> i64 {
    let min = -9223372036854775807 - 1;
    min + min
}
