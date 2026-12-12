fn choose(subject: Result<i64, bool>) -> i64 {
    let Option::Some((value, true)) = subject else { return -1; };
    value
}
