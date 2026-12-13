fn probe() -> i64 {
    (match true { true => { true }, false => { true }, _ => { false } })(missing)
}
