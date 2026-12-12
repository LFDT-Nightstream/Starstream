struct Inner { value: i64 }
enum Flag { On, Off }

fn select(flag: Flag, input: Result<Option<(Flag, bool)>, Inner>) -> i64 {
    match { match flag { Flag::On => { input }, Flag::Off => { input }, } } {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
