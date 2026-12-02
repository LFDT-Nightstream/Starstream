fn triangular(value: i64) -> i64 {
    if (value == 0) {
        return 0;
    }
    let (head, predecessor) = (value, value - 1);
    head + triangular(predecessor)
}

script fn example() -> i64 {
    triangular(6)
}
