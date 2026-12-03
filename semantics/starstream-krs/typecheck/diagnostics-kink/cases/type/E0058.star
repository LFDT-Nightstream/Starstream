fn invalid(result: Result<i64, i64>) {
    let Result::Ok(value) = result else { let fallback = 0; };
}
