enum Flag { On, Off }
struct Inner { value: i64 }

fn partition(input: Result<Flag, Inner>) -> i64 {
    match input {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Flag::On) => { 1 },
        Result::Ok(Flag::Off) => { 2 },
    }
}
