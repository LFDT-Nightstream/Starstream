struct Reading {
    value: i64,
    ready: bool,
}

fn choose(reading: Reading, fallback: i64) -> i64 {
    let Reading { ready: true, value } = reading else {
        return fallback;
    };
    value
}

abi Observations {
    event Value(value: i64);
}

test "Ordinary record Boolean fallback" {
    emit Value(choose(Reading { value: 42, ready: true }, -19));
    emit Value(choose(Reading { value: 88, ready: false }, -19));
}
