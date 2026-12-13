struct Pair { value: i64, ignored: bool } fn f(c: Pair) -> i64 { let Pair { value, ignored: _ } = c; value }
