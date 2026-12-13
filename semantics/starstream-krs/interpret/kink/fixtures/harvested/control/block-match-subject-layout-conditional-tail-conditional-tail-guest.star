struct Inner { value: i64 }
enum Flag { On, Off }

fn select(input: Result<Option<(Flag, bool)>, Inner>) -> i64 {
    match { if (true) { input } else { input } } {
        Result::Err(Inner { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(select(Result::Ok(Option::Some((Flag::On, false)))));
    emit Value(select(Result::Ok(Option::Some((Flag::Off, true)))));
    emit Value(select(Result::Ok(Option::None)));
    emit Value(select(Result::Err(Inner { value: 51 })));
}
