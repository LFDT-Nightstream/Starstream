fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap(((Option::Some(x), false,), Leaf { value, },),) => { 1 },
        _ => { 0 },
    }
}
