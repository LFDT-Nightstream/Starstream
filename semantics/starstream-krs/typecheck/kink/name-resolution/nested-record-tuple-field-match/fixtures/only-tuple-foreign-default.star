struct Inner { value: i64 }
struct Other { value: i64 }
struct Holder { pair: (Inner, bool) }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { pair: (Other { value: _ }, _) } => { 11 },
        _ => { 12 },
    }
}
