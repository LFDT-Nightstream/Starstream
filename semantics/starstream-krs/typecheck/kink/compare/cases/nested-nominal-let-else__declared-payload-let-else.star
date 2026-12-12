enum Flag { On(i64), Off }

fn select(input: Result<Flag, i64>) -> i64 {
    let Result::Ok(Flag::On(value)) = input else { return -1; };
    value
}
