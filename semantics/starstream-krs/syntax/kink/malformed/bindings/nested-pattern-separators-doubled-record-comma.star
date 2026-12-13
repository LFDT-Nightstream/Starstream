fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Leaf { value,, }, _),) => { 1 },
        _ => { 0 },
    }
}
