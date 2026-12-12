script fn result_ok() -> i64 {
    let selected: Result<i64, bool> = Result::Ok(42);
    match selected {
        Result::Ok(payload) => {
            payload
        },
        Result::Err(reason) => {
            if (reason) { 99 } else { 0 - 23 }
        },
    }
}

script fn result_err() -> i64 {
    let selected: Result<i64, bool> = Result::Err(false);
    match selected {
        Result::Ok(payload) => {
            payload
        },
        Result::Err(reason) => {
            if (reason) { 99 } else { 0 - 23 }
        },
    }
}

script fn option_some() -> i64 {
    let selected = Option::Some(31);
    match selected {
        Option::None => {
            0 - 11
        },
        Option::Some(payload) => {
            payload
        },
    }
}

script fn option_none() -> i64 {
    let selected: Option<i64> = Option::None;
    match selected {
        Option::None => {
            0 - 11
        },
        Option::Some(payload) => {
            payload
        },
    }
}
