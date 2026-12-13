enum Color {
    Red,
    Green,
    Blue,
    Yellow(i64, i64),
}

fn test(c: Color) {
    match c {
        Color::Red => {
            0
        },
        Color::Green => {
            1
        },
    }
}
