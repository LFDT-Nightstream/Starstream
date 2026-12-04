enum Choice { Wrap((Option<i64>, bool)) }
fn choose() -> i64 {
    let Choice::Wrap((Option::Some(value), _)) = Choice::Wrap((Option::Some(37), true));
    value
}
