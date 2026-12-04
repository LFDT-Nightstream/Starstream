fn choose(select: bool, input: (Option<i64>, bool), other: (Option<i64>, bool)) -> i64 {
    let (Option::Some(value), true) = (if (select) { input } else { (false, true) }) else { return -1; };
    value
}
