fn first() -> i64 {
    1
}

fn second() -> i64 {
    2
}

script fn run(flag: bool) -> i64 {
    let f = if (flag) { first } else { second };
    f()
}
