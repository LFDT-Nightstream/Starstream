struct Inner { value: i64 }
enum Flag { None, Some((bool, bool)) }

fn select(input: Result<Flag, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((true, _))) => { 1 },
        Result::Ok(Option::Some((false, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
