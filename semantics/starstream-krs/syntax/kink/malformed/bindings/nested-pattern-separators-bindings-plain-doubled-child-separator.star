fn choose(pub input: Root) -> i64 {
    let Root::Wrap((Leaf { value: Tag::On(x,,), }, (),),) = input;
    1
}
