struct Leaf { value: i64 }
fn choose(input: Option<Leaf>) -> i64 {
    let Option::Some(Leaf { value }) = input else { return -1; };
    value
}
