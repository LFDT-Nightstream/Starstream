struct Pair { value: i64 } fn f(c: bool, left: Pair, right: Pair) -> i64 { disclose(if (c) { left } else { right }).value }
