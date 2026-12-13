enum Only { Value(i64, bool) } fn pick(wrapped: Only) -> i64 { let Only::Value(value, _) = wrapped; value }
