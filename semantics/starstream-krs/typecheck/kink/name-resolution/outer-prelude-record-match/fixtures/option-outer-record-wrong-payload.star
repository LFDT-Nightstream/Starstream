struct Leaf { value: i64 }
fn choose(input: Option<bool>) -> i64 {
    match input {
        Option::Some(Leaf { value }) => { value },
        Option::None => { -1 },
    }
}
