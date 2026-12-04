struct Leaf { value: i64 }
fn choose(input: Result<i64, Leaf>) -> i64 {
    match input {
        Result::Err(Leaf { value }) => { value },
        Result::Ok(_) => { -1 },
    }
}
