enum Switch { On, Off }
enum Wire { Ready((Switch, bool)), Empty }
enum Declared { Ready((Switch, bool)), Empty }

fn inspect(input: Wire) -> i64 {
    match input {
        Declared::Ready((Switch::On, _)) => { 1 },
        Declared::Ready((Switch::Off, _)) => { 2 },
        Declared::Empty => { 0 },
    }
}
