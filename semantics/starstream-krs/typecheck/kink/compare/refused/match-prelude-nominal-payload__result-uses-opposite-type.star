fn choose(subject: Result<(i64, bool), bool>) -> i64 {
    let Result::Err((value, true)) = subject else { return -1; };
    value
}
