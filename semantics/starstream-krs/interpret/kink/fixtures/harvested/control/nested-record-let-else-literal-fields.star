struct Reading {
    value: i64,
    code: u8,
    slot: i64,
}

fn choose(reading: Reading) -> i64 {
    let Reading { slot: 7, value, code: 0x2a } = reading else {
        return -19;
    };
    value
}

abi Observations { event Value(value: i64); }

test "Ordinary record integer fields" {
    emit Value(choose(Reading { value: 42, code: 42, slot: 7 }));
    emit Value(choose(Reading { value: 83, code: 43, slot: 7 }));
    emit Value(choose(Reading { value: 89, code: 42, slot: 8 }));
}
