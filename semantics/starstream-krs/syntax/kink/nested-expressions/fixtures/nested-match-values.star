fn nested(value: i64) -> i64 {
    let first = match value {
        0 => { 2 },
        _ => { 3 },
    };
    return match first {
        2 => { 4 },
        _ => { 5 },
    };
}
