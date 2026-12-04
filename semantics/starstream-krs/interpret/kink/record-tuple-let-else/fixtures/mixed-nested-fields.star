struct Detail { value: i64, ready: bool }
struct Reading { data: ((Detail, u8), bool) }

fn choose(reading: Reading) -> i64 {
    let Reading { data: ((Detail { ready: true, value }, 0x2a), false) } = reading else {
        return -27;
    };
    value
}

abi Observations { event Value(value: i64); }

test "Nested tuple and record field projections" {
    emit Value(choose(Reading { data: ((Detail { value: 42, ready: true }, 42), false) }));
    emit Value(choose(Reading { data: ((Detail { value: 99, ready: false }, 42), false) }));
    emit Value(choose(Reading { data: ((Detail { value: 99, ready: true }, 5), false) }));
    emit Value(choose(Reading { data: ((Detail { value: 99, ready: true }, 42), true) }));
}
