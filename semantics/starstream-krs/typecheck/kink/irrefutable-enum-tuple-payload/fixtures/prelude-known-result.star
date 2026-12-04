fn select(input: Result<(bool, i64), bool>) -> i64 {
    let Result::Ok((_, value)) = input;
    value
}
