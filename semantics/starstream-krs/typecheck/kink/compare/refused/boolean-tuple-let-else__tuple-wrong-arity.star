script fn select(flag: i64) -> i64 { let (true, value, _) = (flag == 1, 42) else { return 0; }; value }
