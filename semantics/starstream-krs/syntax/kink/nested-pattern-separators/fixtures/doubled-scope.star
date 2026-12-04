fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((Root::::Tag, _),) => { 1 },
        _ => { 0 },
    }
}
