fn choose(input: Root) -> i64 {
    match input {
        Root::Wrap((x,),) => { 1 },
        _ => { 0 },
    }
}
