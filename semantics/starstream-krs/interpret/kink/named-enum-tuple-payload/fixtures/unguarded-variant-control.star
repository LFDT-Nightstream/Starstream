enum Choice {
    Pick(i64),
    Read { value: i64 },
    Missing,
}

fn positional(choice: Choice) -> i64 {
    let mut Choice::Pick(value) = choice else {
        return -31;
    };
    value = value + 7;
    value
}

fn named(pub choice: Choice) -> i64 {
    let pub mut Choice::Read { value }: Choice = choice else {
        return -41;
    };
    value = value + 9;
    value
}

abi Observations {
    event Value(value: i64);
}

test "Named variant let-else modes" {
    emit Value(positional(Choice::Pick(35)));
    emit Value(positional(Choice::Missing));
    let pub ready = disclose(Choice::Read { value: 33 });
    let pub absent = disclose(Choice::Missing);
    emit Value(named(ready));
    emit Value(named(absent));
}
