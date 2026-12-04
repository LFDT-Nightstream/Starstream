script fn select(flag: i64) -> i64 { let ((true, value), extra) = ((flag == 1, 40), 2) else { return 0; }; value + extra }
