struct Pair {
    first: i64,
    second: i64,
}

enum Choice {
    First(i64),
    Second(i64),
}

script fn read_field() -> i64 {
    let value = Pair { first: 11, second: 22 };
    value.second
}

script fn select_variant() -> i64 {
    let value = Choice::Second(31);
    match value {
        Choice::First(first) => { first },
        Choice::Second(second) => { second },
    }
}

script fn read_tuple() -> i64 {
    let value = (4, 5);
    let (first, second) = value;
    first + second
}
