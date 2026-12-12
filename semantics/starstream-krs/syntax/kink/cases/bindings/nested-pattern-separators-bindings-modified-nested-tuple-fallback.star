fn choose(pub input: Root) -> i64 {
    let mut Root::Wrap((Leaf { value: Tag::On(x,), }, (),),): Root = input else { return 0; };
    1
}
