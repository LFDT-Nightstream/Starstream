enum Recreated {
    None,
    Some(i64),
}

script fn convert(value: Recreated) -> Recreated {
    value
}
