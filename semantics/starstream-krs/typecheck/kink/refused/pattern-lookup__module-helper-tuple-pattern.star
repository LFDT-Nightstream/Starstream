fn chosen() -> i64 { 17 }
fn project(input: (i64, bool)) -> i64 {
    match input { (chosen, _) => { chosen }, }
}
