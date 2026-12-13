contract;

fn value(number: i64, flag: bool) -> i64 {
    if (flag) {
        number
    } else {
        0
    }
}

script fn run() -> i64 {
    value(5, 5)
}
