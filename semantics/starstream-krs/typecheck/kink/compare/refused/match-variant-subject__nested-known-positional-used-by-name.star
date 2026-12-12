enum Inner { Positional(i64, bool), Named { data: i64 }, Empty }
enum Outer { Wrap(i64), Empty }

fn choose(choice: Outer) -> i64 {
    match choice {
        Outer::Wrap(Inner::Positional { data }) => { 1 },
        _ => { 2 },
    }
}
