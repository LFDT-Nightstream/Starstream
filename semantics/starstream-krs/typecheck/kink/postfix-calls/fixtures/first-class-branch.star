fn one() -> i64 { 1 }
fn inc(value: i64) -> i64 { value + 1 }
script fn run() -> i64 { (if (true) { inc } else { inc })(3) }
