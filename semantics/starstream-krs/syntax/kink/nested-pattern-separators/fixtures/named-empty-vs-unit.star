fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Tag::Empty(), ()),) => { 1 },
        _ => { 0 },
    }
}
