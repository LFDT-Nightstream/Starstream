enum Other { Off, On }
enum Flag { On, Off }

fn select(input: Result<Option<(Flag, bool)>, i64>) -> i64 {
    let Result::Ok(Option::Some((Other::On, take))) = input else { return -1; };
    if (take) { 42 } else { 43 }
}
