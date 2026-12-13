script fn select(flag: i64, ready: i64) -> i64 { let ((7, true), value) = ((flag, ready == 1), 42) else { return 0; }; value }
