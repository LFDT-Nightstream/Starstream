enum Inner { Positional(i64, bool), Named { data: i64 }, Empty }
enum Outer { Wrap(i64, bool), Empty }

fn choose(choice: i64) -> i64 {
    match choice {
        Outer::Wrap(Inner::Absent(data)) => { 1 },
        _ => { 2 },
    }
}
