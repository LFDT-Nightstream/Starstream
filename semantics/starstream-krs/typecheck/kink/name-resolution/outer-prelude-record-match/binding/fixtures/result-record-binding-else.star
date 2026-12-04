struct Leaf { value: i64 }
fn choose(input: Result<i64, Leaf>) -> i64 {
    let Result::Err(Leaf { value }) = input else { return -1; };
    value
}
