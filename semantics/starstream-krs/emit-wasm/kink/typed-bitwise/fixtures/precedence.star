script fn prec(a: i64, b: i64, c: i64) -> i64 {
    a | b ^ c & 15 + 1 << 2
}
