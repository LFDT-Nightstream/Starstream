fn swap(pair: (i64, bool)) -> (bool, i64) {
    match pair {
        (a, (b, _)) => {
            (b, a)
        },
    }
}
