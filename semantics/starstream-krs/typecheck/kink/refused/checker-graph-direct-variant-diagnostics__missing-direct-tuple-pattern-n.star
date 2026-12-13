enum Inner { Positional(i64, bool), Named { data: i64 }, Empty }

fn choose(choice: Inner) -> i64 {
    match choice {
        Unbound::Named(data) => { 1 },
        _ => { 2 },
    }
}
