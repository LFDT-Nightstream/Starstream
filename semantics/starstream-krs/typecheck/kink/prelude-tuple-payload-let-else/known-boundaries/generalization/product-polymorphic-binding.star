fn choose() -> i64 {
    let item = (Option::None, true);
    let first: (Option<bool>, bool) = item;
    let second: (Option<i64>, bool) = item;
    1
}
