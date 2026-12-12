struct Point { flag: bool, value: i64 }
fn choose(choice: Point) -> i64 {
    match choice {
        Point { missing: _, value: true } => { 1 },
        _ => { 9 },
    }
}
