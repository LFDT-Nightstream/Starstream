struct Point { flag: bool, value: i64 }
abi Observations { event Value(value: i64); }

struct Other { flag: bool, value: i64 }
fn choose(choice: Other) -> i64 {
    match choice {
        Point { value, flag: true } => { value },
        Point { flag: false, value } => { value + 1 },
    }
}
