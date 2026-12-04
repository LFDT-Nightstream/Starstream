fn probe() -> i64 {
    (match true { true => { inside }, false => { error } })(outside)
}