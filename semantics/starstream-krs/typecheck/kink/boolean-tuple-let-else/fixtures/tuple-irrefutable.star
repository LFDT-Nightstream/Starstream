script fn select(flag: i64) -> i64 { let (ready, value) = (flag == 1, 42) else { return 0; }; if (ready) { value } else { 2 } }
