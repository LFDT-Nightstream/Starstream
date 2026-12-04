struct Point { value: i64 }
fn f(pub p: Point) -> i64 {
    let pub Point { value } = p;
    value = value + 1;
    value
}
