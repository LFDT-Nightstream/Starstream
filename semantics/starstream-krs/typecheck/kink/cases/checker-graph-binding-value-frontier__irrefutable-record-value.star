struct Point { value: i64 }

fn f(point: Point) -> i64 {
    let chosen = {
        let Point { value } = point;
        value
    };
    chosen
}
