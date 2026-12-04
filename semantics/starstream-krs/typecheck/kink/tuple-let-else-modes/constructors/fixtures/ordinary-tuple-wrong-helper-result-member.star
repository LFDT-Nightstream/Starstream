fn echo(input: (Option<i64>, bool)) -> (Option<i64>, bool) {
    input
}

fn choose(input: (Option<i64>, bool)) -> i64 {
    let alias: (Option<i64>, i64) = echo(input);
    let (Option::Some(value), true) = alias else { return -1; };
    value
}
