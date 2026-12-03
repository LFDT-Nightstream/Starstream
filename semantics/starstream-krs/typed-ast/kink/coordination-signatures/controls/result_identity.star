enum Recreated {
    Ok(i64),
    Err(bool),
}

script fn compare_types(result_value: Result<i64, bool>, recreated: Recreated) { }
