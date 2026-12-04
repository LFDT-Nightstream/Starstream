fn choose(b: Option<bool>, a: Option<i64>) -> i64 {
    let Option::Some(value) = a else { return 0; };
    let Option::Some(flag) = b else { return 0; };
    value
}
