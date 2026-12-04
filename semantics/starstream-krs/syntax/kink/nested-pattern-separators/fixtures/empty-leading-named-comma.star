fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Tag::Empty(,), _),) => { 1 },
        _ => { 0 },
    }
}
