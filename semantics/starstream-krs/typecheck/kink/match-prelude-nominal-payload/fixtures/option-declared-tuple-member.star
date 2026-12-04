enum ChoiceBit { On, Off }

fn choose(input: Option<(ChoiceBit, bool)>) -> i64 {
    match input {
        Option::Some((ChoiceBit::On, _)) => { 1 },
        Option::Some((ChoiceBit::Off, _)) => { 2 },
        Option::None => { 3 },
    }
}
