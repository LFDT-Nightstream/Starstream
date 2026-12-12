fn tail(flag: bool) -> i64 {
    if (flag) {
        42
    }
}

fn in_let(flag: bool) -> i64 {
    let x: i64 = if (flag) {
        42
    };
    x
}

fn statement(flag: bool) -> i64 {
    if (flag) {
        42
    }
    0
}
