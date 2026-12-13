struct Pair {
    value: i64,
}

script fn select(value: i64) -> i64 {
    disclose(Pair { value: value }).value
}
