fn choose(input: (Option<i64>, bool, i64)) -> i64 {
    let (Option::Some(value), true) = input else { return -1; };
    value
}
