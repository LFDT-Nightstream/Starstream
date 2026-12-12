fn nested(flag: bool) -> i64 {
    let first = {
        let local = 1;
        local + 2
    };
    choose(
        { first + 1 },
        { 2 + { first + 3 } },
        { false || flag },
    )
}
