fn choose(subject: Option<(i64, bool)>) -> i64 {
    let Option::Some(((_, _), 42)) = subject else { return -1; };
    42
}
