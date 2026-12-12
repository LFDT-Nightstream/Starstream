struct Inner { value: i64 }
enum Flag { On, Off }

struct Envelope { payload: Result<Option<(Flag, bool)>, Inner> }

fn select(input: Envelope) -> i64 {
    match input.payload {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
