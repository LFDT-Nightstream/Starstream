struct Inner { value: i64 }
struct Other { value: i64 }
struct Holder { pair: (Inner, bool) }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { pair: (Inner { value: _ }, true) } => { 11 },
        Holder { pair: (Other { value: _ }, true) } => { 12 },
        Holder { pair: (Inner { value: _ }, false) } => { 13 },
    }
}
