fn unwrap_or_return(result: Result<i64, i64>) -> i64 {
    let chosen = {
        let Result::Ok(value) = result else { return 0; };
        value
    };
    chosen
}
