fn test(o: Option<i64>) -> i64 {
    match o {
        _ => {
            0
        },
        Option::None => {
            1
        },
    }
}
