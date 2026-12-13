struct Leaf { value: i64 }
fn choose(input: Result<Leaf, bool>) -> i64 {
    match input {
        Result::Ok(Leaf { value }) => { value },
        Result::Err(_) => { -1 },
    }
}
