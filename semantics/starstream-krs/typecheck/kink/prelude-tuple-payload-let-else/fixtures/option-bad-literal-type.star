fn choose(subject: Option<(i64, i64)>) -> i64 {
    let Option::Some((value, true)) = subject else { return -1; };
    value
}
