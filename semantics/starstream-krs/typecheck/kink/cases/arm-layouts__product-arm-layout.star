struct Inner { value: i64 }
enum Flag { On, Off }

fn select(pair: (bool, bool), input: Result<Option<(Flag, bool)>, Inner>) -> i64 {
    match { match pair { (true, _) => { input }, (false, _) => { input }, } } {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
