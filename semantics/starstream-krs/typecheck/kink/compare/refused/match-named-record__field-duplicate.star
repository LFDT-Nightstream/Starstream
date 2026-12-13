struct Point { flag: bool, value: i64 }
fn choose(choice: Point) -> i64 {
    match choice {
        Point { flag: true, flag: false, value } => { value },
        _ => { 9 },
    }
}
