fn test() {
    let x: Result<i64, bool> = Result::Ok(42);
    let y = match x {
        Result::Ok(v) => {
            v
        },
        Result::Err(e) => {
            0
        },
    };
}
