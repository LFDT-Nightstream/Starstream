script fn option_value(has_value: bool) -> Option<i64> {
    if (has_value) {
        Option::Some(0 - 17)
    } else {
        Option::None
    }
}
