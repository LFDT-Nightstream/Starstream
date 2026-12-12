struct Inner { value: i64 }
enum Flag { On, Off }

struct Envelope { payload: Result<Option<(Flag, bool)>, Inner> }

struct Wrapper { envelope: Envelope }

fn select(input: Wrapper) -> i64 {
    match input.envelope.payload {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
