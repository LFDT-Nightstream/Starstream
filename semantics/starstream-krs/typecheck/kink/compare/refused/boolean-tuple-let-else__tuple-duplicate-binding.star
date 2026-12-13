script fn select(flag: i64) -> i64 { let value = 0; let (true, value) = (flag == 1, 42) else { return 0; }; value }
