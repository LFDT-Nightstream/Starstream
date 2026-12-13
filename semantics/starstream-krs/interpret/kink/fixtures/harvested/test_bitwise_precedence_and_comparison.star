
script fn prec(a: i64, b: i64, c: i64) -> i64 {
    a | b ^ c & 15 + 1 << 2
}

script fn mask_eq(a: i64, mask: i64) -> bool {
    a & mask == 0
}
