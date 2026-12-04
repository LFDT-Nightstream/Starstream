struct Point { flag: bool, value: i64 }
abi Observations { event Value(value: i64); }

fn choose(choice: i64) -> i64 {
    match choice {
        Point { value, missing: true } => { value },
        Point { flag: false, value } => { value + 1 },
    }
}
