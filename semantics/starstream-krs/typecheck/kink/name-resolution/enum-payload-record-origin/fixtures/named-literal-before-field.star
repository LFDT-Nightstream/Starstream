struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Wrong { flag: i64, value: i64 }
enum Choice { Item(Inner), Named { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    match input {
        Choice::Named { item: Inner { flag: 7, absent: _ } } => { 1 },
        _ => { 0 },
    }
}
