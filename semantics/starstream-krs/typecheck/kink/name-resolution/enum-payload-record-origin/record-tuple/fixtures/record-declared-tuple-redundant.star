enum Payload { Pair((Option<i64>, bool)) }
struct Holder { tag: Payload }
enum Outer { Wrap(Holder) }
fn choose(input: Outer) -> i64 {
    match input {
        Outer::Wrap(Holder { tag: Payload::Pair((Option::Some(value), true)) }) => { value },
        Outer::Wrap(Holder { tag: Payload::Pair((Option::Some(value), true)) }) => { value },
        _ => { -1 },
    }
}
