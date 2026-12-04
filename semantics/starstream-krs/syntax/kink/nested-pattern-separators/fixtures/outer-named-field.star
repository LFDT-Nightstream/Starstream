fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap { fields: (Option::None, Leaf { value },), } => { 1 },
        _ => { 0 },
    }
}
