struct Inner { value: i64 }

enum ChoiceBit { On, Off }
enum Alternate { On, Off }

fn choose(input: Result<(ChoiceBit, bool), Inner>) -> i64 {
    match input {
        Result::Ok((Alternate::On, _)) => { 1 },
        Result::Ok((Alternate::Off, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
