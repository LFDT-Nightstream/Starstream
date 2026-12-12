struct InnerA { value: i64 }
struct InnerB { value: i64 }
enum Flag { On, Off }

fn select(pick: bool, left: Result<Option<(Flag, bool)>, InnerA>, right: Result<Option<(Flag, bool)>, InnerB>) -> i64 {
    match { match pick { true => { right }, false => { left }, } } {
        Result::Err(InnerB { value }) => { value },
        Result::Ok(Option::Some((Flag::On, _))) => { 1 },
        Result::Ok(Option::Some((Flag::Off, _))) => { 2 },
        Result::Ok(Option::None) => { 3 },
    }
}
