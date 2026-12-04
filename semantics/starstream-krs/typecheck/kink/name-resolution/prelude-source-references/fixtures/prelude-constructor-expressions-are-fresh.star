fn choose() -> i64 {
    let a: Option<i64> = Option::Some(5);
    let b: Option<bool> = Option::Some(true);
    let Option::Some(value) = a else { return 0; };
    value
}
