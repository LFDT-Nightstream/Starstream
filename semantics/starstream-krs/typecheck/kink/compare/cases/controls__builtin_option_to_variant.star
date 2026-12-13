enum Recreated {
    None,
    Some(i64),
}

script fn convert(value: Option<i64>) -> Recreated {
    value
}
