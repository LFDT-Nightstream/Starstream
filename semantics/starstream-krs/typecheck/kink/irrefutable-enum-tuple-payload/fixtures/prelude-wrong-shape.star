fn select(input: Option<bool>) -> i64 {
    let Option::Some((_, value)) = input;
    value
}
