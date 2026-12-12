script fn select(input: i64) -> i64 {
    let mut count = 0;
    let _ = {
        count = count + 1;
        input
    };
    let mut _: i64 = {
        count = count + 2;
        input
    };
    let _name = input + count;
    _name
}
