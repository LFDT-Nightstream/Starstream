fn optional(present: bool) -> Option<i64> {
    if (present) {
        Option::Some(40)
    } else {
        Option::None
    }
}

fn result(present: bool) -> Result<i64, bool> {
    if (present) {
        Result::Ok(2)
    } else {
        Result::Err(false)
    }
}

script fn inspect(present: bool) -> i64 {
    let selected: bool = present;
    let n = match optional(selected) {
        Option::Some(value) => { value },
        Option::None => { 1 }
    };
    match result(selected) {
        Result::Ok(value) => { n + value },
        Result::Err(_) => { n }
    }
}
