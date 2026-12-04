fn choose(input: Root) -> i64 {
    match input {
        pkg::Root::Wrap((pkg::Leaf { value: pkg::Tag::On(x,), }, (),),) => { 1 },
        _ => { 0 },
    }
}
