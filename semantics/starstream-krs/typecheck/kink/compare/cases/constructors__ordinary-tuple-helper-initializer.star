fn echo(input: (Option<i64>, bool)) -> (Option<i64>, bool) {
    input
}

fn choose(input: (Option<i64>, bool)) -> i64 {
    let (Option::Some(value), true) = echo(input) else { return -1; };
    value
}
