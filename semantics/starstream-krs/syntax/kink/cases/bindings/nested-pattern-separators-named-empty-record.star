fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Empty {}, Option::None),) => { 1 },
        _ => { 0 },
    }
}
