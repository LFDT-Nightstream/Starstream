enum Pair { Item(i64, bool), Empty }
fn pick(wrapped: i64) -> i64 { let Pair::Item(value, value) = wrapped else { return 0; }; value }
