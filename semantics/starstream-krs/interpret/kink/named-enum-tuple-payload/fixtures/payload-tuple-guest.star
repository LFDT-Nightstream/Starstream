enum Reading {
    Data { payload: (i64, bool), gate: (u8, bool) },
    Missing,
}

abi Observations { event Value(value: i64); }

fn choose(pub reading: Reading, other: i64) -> i64 {
    let pub mut Reading::Data { gate: (0x2a, false), payload: (value, true) }: Reading = reading else {
        emit Value(99);
        return other;
    };
    value = value + 5;
    value
}

fn choose_any(reading: Reading) -> i64 {
    let Reading::Data { gate: _, payload: (value, _) } = reading else {
        return -47;
    };
    value
}

test "Anonymous tuple in named variant payload" {
    let pub ready = disclose(Reading::Data { payload: (37, true), gate: (42, false) });
    let pub bad_payload = disclose(Reading::Data { payload: (37, false), gate: (42, false) });
    let pub bad_gate = disclose(Reading::Data { payload: (37, true), gate: (43, false) });
    let pub missing = disclose(Reading::Missing);
    emit Value(choose(ready, -19));
    emit Value(choose(bad_payload, -19));
    emit Value(choose(bad_gate, -19));
    emit Value(choose(missing, -19));
    emit Value(choose_any(bad_payload));
    emit Value(choose_any(missing));
}
