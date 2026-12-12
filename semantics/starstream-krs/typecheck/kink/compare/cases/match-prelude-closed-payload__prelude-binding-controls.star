fn choose_option(subject: Option<i64>) -> i64 {
    let Option::Some(value) = subject else { return 0; };
    value
}

fn choose_result(subject: Result<i64, bool>) -> i64 {
    let Result::Ok(value) = subject else { return 0; };
    value
}
