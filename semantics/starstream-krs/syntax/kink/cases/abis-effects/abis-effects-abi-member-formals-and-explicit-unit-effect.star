
abi Interface {
    event Plain(value: bool,);
    event Revealed(pub value: bool,);
    fn reset(value: bool,);
    effect Reply() -> ();
}
