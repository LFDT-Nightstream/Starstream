script fn exposed() -> i64 {
    0
}

fn calculate(flag: bool, amount: i64) -> i64 {
    if (flag) { amount } else { 0 }
}

fn check() -> i64 {
    let selected = calculate;
    0
}
