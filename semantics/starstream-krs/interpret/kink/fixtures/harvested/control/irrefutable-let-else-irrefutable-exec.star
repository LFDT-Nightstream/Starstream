abi Observations {
    event Value(value: i64);
}

struct Point {
    value: i64,
}

fn make_pair() -> (i64, bool) {
    emit Value(11);
    (7, true)
}

fn make_point() -> Point {
    emit Value(12);
    Point { value: 8 }
}

fn read_tuple() -> i64 {
    let (value, _) = make_pair() else {
        emit Value(91);
        return 0;
    };
    value
}

fn read_record() -> i64 {
    let Point { value } = make_point() else {
        emit Value(92);
        return 0;
    };
    value
}

test "Irrefutable fallback stays unreachable" {
    emit Value(read_tuple());
    emit Value(read_record());
}
