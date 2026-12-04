fn choose() -> i64 {
    let Option::Some((value, true)) = Option::Some((Option::None, true)) else {
        return -19;
    };
    let first: Option<bool> = value;
    let second: Option<i64> = value;
    1
}
