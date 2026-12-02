fn swap(pair: (i64, bool)) -> (bool, i64) {
    match pair {
        (number, flag) => {
            (flag, number)
        },
    }
}

script fn inspect(pair: (i64, bool), adjustment: Result<i64, bool>) -> i64 {
    let value = match swap(pair) {
        (true, payload) => {
            payload
        },
        (false, _) => {
            0
        },
    };
    match adjustment {
        Result::Ok(delta) => {
            value + delta
        },
        Result::Err(_) => {
            value
        },
    }
}
