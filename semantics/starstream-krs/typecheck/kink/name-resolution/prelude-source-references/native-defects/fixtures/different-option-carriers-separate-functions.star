fn number(a: Option<i64>) -> i64 {
    let Option::Some(value) = a else { return 0; };
    value
}

fn flag(b: Option<bool>) -> bool {
    let Option::Some(flag) = b else { return false; };
    flag
}
