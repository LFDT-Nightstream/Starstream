
script fn matched() -> i64 {
    let 1 = 1 else { return 0; };
    42
}

script fn unmatched() -> i64 {
    let 1 = 2 else { return 7; };
    42
}
