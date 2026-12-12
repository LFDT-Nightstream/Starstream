fn probe() -> i64 {
    (match true { true => { let byte: u8 = 256; error } })(missing)
}
