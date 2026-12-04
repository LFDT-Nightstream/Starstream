fn probe() -> i64 {
    (match true { true => { error } })(missing)
}