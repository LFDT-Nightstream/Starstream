struct Point { flag: bool, value: i64 }
fn choose(choice: Point) -> i64 {
    match choice {
        Point { value: true, missing: _ } => { 1 },
        _ => { 9 },
    }
}
