fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Leaf { value }, Tag::On),) => { 1 },
        _ => { 0 },
    }
}
