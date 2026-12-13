enum Flag { On, Off }
enum Other { On, Off }


fn select(input: Result<Other, i64>) -> i64 {
    let Result::Ok(Flag::On) = input else { return -1; };
    42
}
