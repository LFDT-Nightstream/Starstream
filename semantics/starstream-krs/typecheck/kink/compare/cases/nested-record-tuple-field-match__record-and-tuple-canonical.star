struct Inner { value: i64 }
struct Other { value: i64 }
struct Holder { pair: (Inner, bool) }
struct Outer { marker: Inner, holder: Holder }

fn choose(input: Outer) -> i64 {
    match input {
        Outer { marker: Inner { value: _ }, holder: Holder { pair: (Inner { value: _ }, _) } } => { 11 },
    }
}
