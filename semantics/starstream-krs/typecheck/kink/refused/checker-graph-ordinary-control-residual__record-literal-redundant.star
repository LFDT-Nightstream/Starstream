struct Point { value: i64, flag: bool }

fn choose() -> i64 {
    match (Point { value: 7, flag: true }) {
        Point { value, flag: _ } => { value },
        _ => { 0 },
    }
}
