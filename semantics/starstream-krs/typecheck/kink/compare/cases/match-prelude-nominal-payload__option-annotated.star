fn choose(subject: Option<(i64, bool)>) -> i64 {
    let Option::Some((value, true)): Option<(i64, bool)> = subject else { return -1; };
    value
}
