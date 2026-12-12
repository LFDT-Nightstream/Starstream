fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Root::Leaf::Level::On(value,), _),) => { 1 },
        _ => { 0 },
    }
}
