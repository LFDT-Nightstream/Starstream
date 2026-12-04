struct Inner { flag: bool, value: i64 }
enum Choice { Item(Result<bool, bool>, Inner), Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Item(Result::Ok(true), Inner { flag: true, value }) => { value },
        Choice::Item(Result::Ok(false), Inner { flag: false, value }) => { value },
        Choice::Item(Result::Ok(true), Inner { flag: false, value }) => { value },
        Choice::Item(Result::Ok(false), Inner { flag: true, value }) => { value },
        Choice::Item(Result::Err(_), Inner { value, flag: _ }) => { value },
        Choice::Empty => { 0 },
    }
}
