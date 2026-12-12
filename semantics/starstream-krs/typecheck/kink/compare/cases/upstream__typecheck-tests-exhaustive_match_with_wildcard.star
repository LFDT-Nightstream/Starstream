enum Color {
    Red,
    Green,
    Blue,
}

fn test(c: Color) -> i64 {
    match c {
        Color::Red => {
            0
        },
        _ => {
            1
        },
    }
}
