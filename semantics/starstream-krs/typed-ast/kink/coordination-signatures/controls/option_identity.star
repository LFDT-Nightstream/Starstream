enum Recreated {
    None,
    Some(i64),
}

script fn compare_types(option: Option<i64>, recreated: Recreated) { }
