struct Point { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
abi Observations { event Value(value: i64); }

fn choose(choice: Point) -> i64 {
    match choice {
        Other { value, flag: true } => { value + 7 },
        Point { flag: false, value } => { value + 4 },
        _ => { 9 },
    }
}

test "Observe" {
    emit Value(choose(Point { flag: true, value: 50 }));
    emit Value(choose(Point { flag: false, value: 50 }));
}
