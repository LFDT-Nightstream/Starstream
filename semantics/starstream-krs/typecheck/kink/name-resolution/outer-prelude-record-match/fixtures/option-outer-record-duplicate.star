struct Leaf { value: i64 }
fn choose(input: Option<Leaf>) -> i64 {
    match input {
        Option::Some(Leaf { value }) => { value },
        Option::Some(Leaf { value }) => { value },
        Option::None => { -1 },
    }
}
