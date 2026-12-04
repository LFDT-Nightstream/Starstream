fn probe() -> i64 {
    (match true { true => { error }, false => { error } })(missing)
}