fn choose(subject: Option<(i64, bool)>, original: i64) -> i64 {
    let Option::Some((value, true)) = subject else { return original; };
    value
}
