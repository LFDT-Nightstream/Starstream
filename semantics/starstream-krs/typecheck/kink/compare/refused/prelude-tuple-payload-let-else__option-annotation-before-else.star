fn choose(subject: i64) -> i64 {
    let Option::Some((value, true)): Option<(i64, bool)> = subject else { (); };
    value
}
