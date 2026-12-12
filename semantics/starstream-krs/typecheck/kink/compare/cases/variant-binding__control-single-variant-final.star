enum Only { Value(i64) } fn pick(wrapped: Only) { let Only::Value(value) = wrapped; }
