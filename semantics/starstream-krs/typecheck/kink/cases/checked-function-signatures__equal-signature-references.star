script fn exposed() -> i64 {
    0
}

fn left() -> i64 {
    1
}

fn right() -> i64 {
    2
}

fn check(choice: bool) -> i64 {
    let first = left;
    let second = right;
    let selected = if (choice) { left } else { right };
    0
}
