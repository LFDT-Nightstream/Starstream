enum Choice { First(i64) }

fn unwrap_or_return(result: Result<i64, i64>, choice: Choice) -> i64 {
    let Result::Ok(value) = result else {
        let Choice::First(fallback) = choice;
        return fallback;
    };
    value
}
