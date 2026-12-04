fn choose(input: (Option<i64>, bool)) -> i64 {
    let alias: (Option<i64>, bool, i64) = input;
    let (Option::Some(value), true) = alias else { return -1; };
    value
}
