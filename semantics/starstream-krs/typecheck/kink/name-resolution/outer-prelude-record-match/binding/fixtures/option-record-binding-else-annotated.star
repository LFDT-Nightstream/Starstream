struct Leaf { value: i64 }
fn choose(input: Option<Leaf>) -> i64 {
    let Option::Some(Leaf { value }): Option<Leaf> = input else { return -1; };
    value
}
