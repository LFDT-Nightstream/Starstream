fn probe() -> i64 {
    (match true { true => { true } })(missing)
}
