fn choose(pub input: i64) -> i64 {
    let pub negated = -input;
    let pub ordered = negated < 0;
    let pub marker = ();
    if (ordered) { negated } else { input }
}
