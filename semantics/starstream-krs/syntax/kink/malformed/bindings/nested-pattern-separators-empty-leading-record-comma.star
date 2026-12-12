fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Empty {,}, _),) => { 1 },
        _ => { 0 },
    }
}
