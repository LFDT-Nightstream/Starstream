fn choose(input: (Option<i64>, bool)) -> i64 {
    let (Option::Some(value), true): (Option<i64>, bool) = input else { return -1; };
    value
}
