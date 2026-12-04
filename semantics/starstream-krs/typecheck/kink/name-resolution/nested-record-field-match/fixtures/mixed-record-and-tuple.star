struct Inner { value: i64 }
struct Holder { point: Inner, pair: (bool, bool) }
fn choose(input: Holder) -> i64 {
    match input {
        Holder { point: Inner { value: _ }, pair: (true, _) } => { 11 },
        Holder { pair: (false, _), point: Inner { value: _ } } => { 22 },
    }
}
