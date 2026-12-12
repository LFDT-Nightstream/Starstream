struct Point { value: i64, flag: bool }

fn point() -> Point {
    Point { value: 7, flag: true }
}

fn choose() -> i64 {
    match point() {
        Point { value, flag: true } => { value },
        Point { value, flag: false } => { value },
    }
}
