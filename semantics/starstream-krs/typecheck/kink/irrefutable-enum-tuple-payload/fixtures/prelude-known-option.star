fn select(input: Option<(bool, i64)>) -> i64 {
    let Option::Some((_, value)) = input;
    value
}
