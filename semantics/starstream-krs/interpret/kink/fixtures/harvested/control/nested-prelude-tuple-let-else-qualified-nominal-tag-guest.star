enum Flag { On, Off }

fn select(input: Result<Option<(Flag, bool)>, i64>) -> i64 {
    let Result::Ok(Option::Some((Flag::On, take))) = input else { return -1; };
    if (take) { 42 } else { 43 }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(select(Result::Ok(Option::Some((Flag::On, true)))));
    emit Value(select(Result::Ok(Option::Some((Flag::On, false)))));
    emit Value(select(Result::Ok(Option::Some((Flag::Off, false)))));
    emit Value(select(Result::Ok(Option::None)));
    emit Value(select(Result::Err(7)));
}
