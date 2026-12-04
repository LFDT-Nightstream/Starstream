script fn select(flag: i64) -> i64 { let value = 9; { let (true, value) = (flag == 1, 42) else { return value; }; value } }
