fn choose(subject: Option<(i64, bool)>) -> i64 {
    let Option::Some((value, true)) = subject else { return value; };
    value
}
