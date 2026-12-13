fn double(n: i64) -> i64 {
    n + n
}

fn test() {
    let value = double(double(5));
}
