fn read(value: (bool, bool)) -> i64 {
    match value {
        (true, _) => { 1 },
        (false, true) => { 2 },
        (false, false) => { 3 },
    }
}
