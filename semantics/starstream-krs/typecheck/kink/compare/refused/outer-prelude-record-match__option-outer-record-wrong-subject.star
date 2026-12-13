struct Leaf { value: i64 }
fn choose(input: bool) -> i64 {
    match input {
        Option::Some(Leaf { value }) => { value },
        _ => { -1 },
    }
}
