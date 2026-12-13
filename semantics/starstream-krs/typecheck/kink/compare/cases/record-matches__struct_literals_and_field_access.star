struct Point {
    x: i64,
    y: i64,
}

fn total(point: Point) -> i64 {
    let translated = Point {
        x: point.x + 1,
        y: point.y + 1,
    };

    translated.x + translated.y
}
