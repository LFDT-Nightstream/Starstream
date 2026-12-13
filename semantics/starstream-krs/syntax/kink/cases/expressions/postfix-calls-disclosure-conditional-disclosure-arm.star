struct Pair { value: i64 } fn f(c: bool, left: Pair, right: Pair) -> i64 { if (c) { disclose(left) } else { right }.value }
