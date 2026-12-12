fn test(pair: (bool, bool)) -> i64 {
    match pair {
        (true, _) => {
            1
        },
        (false, _) => {
            0
        },
    }
}
