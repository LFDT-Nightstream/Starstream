enum Inner { Positional(i64, bool), Named { data: i64 }, Empty }
enum Outer { Wrap(Inner), Empty }

fn choose(choice: Outer) -> i64 {
    match choice {
        Outer::Wrap(Inner::Named) => { 1 },
        _ => { 2 },
    }
}
