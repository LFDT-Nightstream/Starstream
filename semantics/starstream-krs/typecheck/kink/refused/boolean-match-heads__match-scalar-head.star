fn probe() -> i64 {
    (match true { true => { 1 }, false => { 2 } })(missing)
}