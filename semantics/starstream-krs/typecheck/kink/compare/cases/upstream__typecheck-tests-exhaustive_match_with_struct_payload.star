struct Point {
    x: i64,
    y: i64,
}

enum Shape {
    Circle(i64),
    Rectangle { width: i64, height: i64 },
}

fn test(s: Shape) -> i64 {
    match s {
        Shape::Circle(radius) => {
            radius
        },
        Shape::Rectangle { width, height } => {
            width + height
        },
    }
}
