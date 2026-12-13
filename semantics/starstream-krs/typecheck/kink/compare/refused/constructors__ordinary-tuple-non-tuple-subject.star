fn choose(input: bool) -> i64 {
    let (Option::Some(value), true) = input else { return -1; };
    value
}
