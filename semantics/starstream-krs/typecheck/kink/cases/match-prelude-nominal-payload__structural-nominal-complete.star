struct Inner { value: i64 }

enum ChoiceBit { On, Off }

fn choose(input: Result<(ChoiceBit, bool), Inner>) -> i64 {
    match input {
        Result::Ok((ChoiceBit::On, _)) => { 1 },
        Result::Ok((ChoiceBit::Off, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
