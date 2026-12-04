struct Inner { value: i64 }
struct Other { value: i64 }
struct Holder { pair: (bool, (Inner, bool)) }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { pair: (_, (Inner { value: _ }, _)) } => { 11 },
    }
}
