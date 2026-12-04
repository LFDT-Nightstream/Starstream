fn choose(input: Option<i64>) -> i64 {
    let Option::Some(value) = input else { return 0; };
    value
}
