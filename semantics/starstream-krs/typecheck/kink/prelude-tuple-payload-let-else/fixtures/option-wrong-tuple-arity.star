fn choose(subject: Option<(i64, bool, bool)>) -> i64 {
    let Option::Some((value, true)) = subject else { return -1; };
    value
}
