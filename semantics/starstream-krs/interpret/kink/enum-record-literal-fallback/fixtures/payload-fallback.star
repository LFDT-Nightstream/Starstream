enum Choice {
    Hit { value: i64, code: u8, ready: bool, serial: i64 },
    Missing,
}

abi Observations { event Value(value: i64); }

fn choose(choice: Choice, other: i64) -> i64 {
    let mut Choice::Hit { ready: true, code: 0x2a, serial: 7, value }: Choice = choice else {
        emit Value(99);
        return other;
    };
    value = value + 5;
    value
}

test "Enum record payload and tag fallback" {
    emit Value(choose(Choice::Hit { value: 37, code: 42, ready: true, serial: 7 }, -19));
    emit Value(choose(Choice::Hit { value: 37, code: 43, ready: true, serial: 7 }, -19));
    emit Value(choose(Choice::Hit { value: 37, code: 42, ready: false, serial: 7 }, -19));
    emit Value(choose(Choice::Hit { value: 37, code: 42, ready: true, serial: 8 }, -19));
    emit Value(choose(Choice::Missing, -19));
}
