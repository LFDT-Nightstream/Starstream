fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Tag::On { value: Option::Some(x), }, _),) => { 1 },
        _ => { 0 },
    }
}
