struct Detail { marker: bool }
fn check(d: Detail) -> i64 {
    let Detail { marker: 2 } = d else { return -1; };
    1
}
