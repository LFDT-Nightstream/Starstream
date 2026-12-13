struct Point {
    value: i64,
}

fn choose(flag: bool, point: Point) -> i64 {
    let (true, selected) = (flag, 42) else {
        let Point { value } = point;
        return value;
    };
    selected
}
