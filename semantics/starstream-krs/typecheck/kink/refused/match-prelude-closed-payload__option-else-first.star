fn choose(subject: i64) -> i64 {
    let Option::Some((value, true), _) = subject else { (); };
    value
}
