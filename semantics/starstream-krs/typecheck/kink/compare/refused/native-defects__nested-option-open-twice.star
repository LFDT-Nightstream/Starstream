fn choose(input: Option<Option<i64>>) -> i64 {
    let Option::Some(inner) = input else { return 0; };
    let Option::Some(value) = inner else { return 0; };
    value
}
