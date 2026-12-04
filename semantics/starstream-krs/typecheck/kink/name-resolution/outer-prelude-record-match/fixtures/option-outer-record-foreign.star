struct Leaf { value: i64 }
struct Other { value: i64 }
fn choose(input: Option<Leaf>) -> i64 {
    match input {
        Option::Some(Other { value }) => { value },
        Option::None => { -1 },
    }
}
