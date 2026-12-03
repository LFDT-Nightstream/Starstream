fn follow(value: i64) -> i64 {
    { 1 }
    match value {
        0 => { 2 },
        _ => { 3 },
    }
    { 4 };
    match value {
        _ => { 5 },
    };
    6
}
