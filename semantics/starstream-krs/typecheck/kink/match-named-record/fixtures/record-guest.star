struct Point { flag: bool, value: i64 }
abi Observations { event Value(value: i64); }

fn choose(choice: Point) -> i64 {
    match choice {
        Point { value, flag: true } => { value },
        Point { flag: false, value } => { value + 1 },
    }
}

test "Observe" {
    emit Value(choose(Point { flag: true, value: 41 }));
    emit Value(choose(Point { flag: false, value: 41 }));
}
