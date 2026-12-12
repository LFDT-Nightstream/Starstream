enum Pair { Item(i64, bool), Empty } fn pick(wrapped: Pair) -> i64 { let Pair::Item(value, value) = wrapped; value }
