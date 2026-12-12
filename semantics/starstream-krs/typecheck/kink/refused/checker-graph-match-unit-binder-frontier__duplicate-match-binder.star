fn test(pair: (bool, bool)) -> i64 {
    match pair {
        (x, x) => {
            1
        },
        (false, _) => {
            0
        },
    }
}
