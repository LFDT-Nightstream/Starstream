enum Flag { On, Off }

fn select(input: Result<Option<(Flag, bool)>, i64>) -> i64 {
    let Result::Ok(Option::Some((Flag::On, take))) = input else { return if (take) { 9 } else { -1 }; };
    if (take) { 42 } else { 43 }
}
