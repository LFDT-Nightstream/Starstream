enum Inner { Positional(i64, bool), Named { data: i64 }, Empty }

fn choose(choice: Inner) -> i64 {
    match choice {
        Inner::Positional => { 1 },
        _ => { 2 },
    }
}
