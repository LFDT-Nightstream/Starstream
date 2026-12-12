fn test() {
    let x = Option::Some(42);
    let y = match x {
        Option::Some(v) => {
            v
        },
        Option::None => {
            0
        },
    };
}
