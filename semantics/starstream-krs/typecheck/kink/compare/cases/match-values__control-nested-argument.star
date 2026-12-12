fn sum(a: i64, b: i64, c: i64) -> i64 { a + b + c }

fn test(flag: bool, source: Option<i64>) -> i64 {
    sum(1, match source {
        Option::Some(n) => { if (flag) { n } else { n + 1 } },
        Option::None => { 0 },
    }, 3)
}
