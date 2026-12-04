struct Point { value: i64 }
fn show(pub x: i64) -> i64 { x }
fn f(pub p: Point) -> i64 {
    let pub mut Point { value } = p;
    value = value + 1;
    show(value)
}
