enum Inner { Value { data: i64 }, Empty }
enum Outer { Wrap(i64), Empty }

fn choose(choice: Outer) -> i64 {
    match choice {
        Outer::Wrap(Inner::Value { data }) => { 1 },
        _ => { 2 },
    }
}
