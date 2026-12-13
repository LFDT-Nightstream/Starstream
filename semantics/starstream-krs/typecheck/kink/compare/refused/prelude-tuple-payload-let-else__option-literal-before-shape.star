fn choose(subject: Option<(i64, bool)>) -> i64 {
    let Option::Some((true, (_, _))) = subject else { return -1; };
    42
}
