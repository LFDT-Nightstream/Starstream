fn choose(input: (Option<i64>, bool)) -> i64 {
    let (Option::Some(value, duplicate), true) = input else { return -1; };
    value
}
