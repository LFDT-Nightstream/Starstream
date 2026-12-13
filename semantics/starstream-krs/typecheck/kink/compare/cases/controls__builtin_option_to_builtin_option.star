enum Recreated {
    None,
    Some(i64),
}

script fn convert(value: Option<i64>) -> Option<i64> {
    value
}
