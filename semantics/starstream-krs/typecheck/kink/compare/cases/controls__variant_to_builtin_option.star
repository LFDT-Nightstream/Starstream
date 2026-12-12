enum Recreated {
    None,
    Some(i64),
}

script fn convert(value: Recreated) -> Option<i64> {
    value
}
