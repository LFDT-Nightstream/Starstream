struct Gate { open: bool }
struct Inner { value: i64 }
enum Flag { On, Off }

fn select(gate: Gate, input: Result<Option<(Flag, bool)>, Inner>) -> i64 {
    match { match gate { Gate { open: true } => { input }, Gate { open: false } => { input }, } } {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
