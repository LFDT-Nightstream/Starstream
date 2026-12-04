fn probe() -> i64 {
    (if (true) { return 9; } else { return 8; })(missing)
}