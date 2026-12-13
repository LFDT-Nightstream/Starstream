fn test(source: Option<i64>) -> i64 {
    1 + (match source {
        Option::Some(n) => { let n = n + 1; n },
        Option::None => { 0 },
    })
}
